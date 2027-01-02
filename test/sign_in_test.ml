open Harness
open Persistence.Sqlite3
module G = QCheck2.Gen
module Lists = Proof.Lists
module Error = Port.Error
module Otps = Core.Otps.Make (Migrate.Context) (Stores)
open Lwt_result.Syntax

let proof =
  G.oneof
    [
      G.pure Domain.Auth.Link;
      G.pure Domain.Auth.Email;
      G.map (fun n -> Domain.Auth.Passkey (Domain.Passkey.Id.of_int n)) Gen.id;
    ]

let otp user = Printf.sprintf "%06d" (Domain.User.Id.to_int user)
let fresh user = (otp user, "digest-" ^ otp user)
let matches given (c : _ Domain.Otp.t) = c.digest = "digest-" ^ given
let now = 1_000_000

let issued user expires : Domain.Otp.(id t) =
  { id = Domain.Otp.Id.of_int 1; user; digest = ""; expires; tries = 0 }

let shared db =
  let* h = Auth_test.household db 3 in
  let a, b, c =
    match Lists.to_list h.users with
    | [ a; b; c ] -> (a, b, c)
    | _ -> failwith "expected three users"
  in
  let email = Result.get_ok (Domain.Contact.parse_email "us@example.com") in
  let other = Result.get_ok (Domain.Contact.parse_email "them@example.com") in
  let* () =
    Port.each
      (fun ((u : Domain.User.t), e) ->
        Repo.User.update ~db u.id { u.profile with email = Some e })
      [ (a, email); (b, email); (c, other) ]
  in
  let+ _ =
    Repo.Links.insert ~db
      (Option.get (Domain.Auth.make h ~links:[] [ a.id; b.id; c.id ]))
  in
  (Migrate.context db, a, b, email)

let refused = function
  | Ok None -> Lwt_result.return true
  | Ok (Some _) -> Lwt_result.return false
  | Error e -> Lwt_result.fail e

let accepted r = Lwt_result.map Option.get r

let suite =
  suite "Sign-in"
    [
      property "a link admits only those who sign in by link"
        G.(triple Gen.profile (oneof_list Domain.User.sign_ins) proof)
        (fun (profile, sign_in, p) ->
          let u = { (Gen.with_id 1 profile) with sign_in } in
          match (Domain.Auth.admit p u, p, sign_in) with
          | Moved_on, Link, (Email | Passkey) -> true
          | Admitted, _, _ -> p <> Link || sign_in = Link
          | Moved_on, _, _ -> false);
      property
        "anyone may change a link member's details, but only the member \
         themselves a protected one's, and never their email"
        G.(triple Gen.profile Gen.profile (oneof_list Domain.User.sign_ins))
        (fun (current, draft, sign_in) ->
          let current = { (Gen.with_id 1 current) with sign_in } in
          let changes =
            List.map
              (fun (Domain.User.Any f) ->
                Domain.User.Change (f, Domain.User.get draft f))
              Domain.User.all
          in
          let self =
            Domain.User.revise ~editor:(Domain.User.Id.of_int 1) current changes
          and other =
            Domain.User.revise ~editor:(Domain.User.Id.of_int 2) current changes
          in
          match sign_in with
          | Link -> self = Some draft && other = self
          | Email | Passkey ->
              self = Some { draft with email = current.profile.email }
              && other = None);
      property
        "a member saves their own details from the fields they're shown, \
         keeping the email they sign in with"
        G.(pair Gen.profile Gen.profile)
        (fun (stored, posted) ->
          List.for_all
            (fun (sign_in : Domain.User.sign_in) ->
              let u = { (Gen.with_id 1 stored) with sign_in } in
              let editable = Domain.User.editable ~editor:u.id u in
              let shown = Wire.User.names editable in
              let form =
                List.filter
                  (fun (k, _) -> List.mem k shown)
                  (Wire.User.encode posted)
              in
              let email =
                match sign_in with
                | Link -> posted.email
                | Email | Passkey -> stored.email
              in
              match Wire.Form.Answer.changes editable u.id [] form with
              | Ok (changes, []) ->
                  Domain.User.revise ~editor:u.id u changes
                  = Some { posted with email }
              | Ok _ | Error _ -> false)
            Domain.User.sign_ins);
      property
        "a otp email shows each otp plainly, and one for signing in links to \
         the otp page with it filled in"
        G.(pair Gen.email (list_size (int_range 1 3) (int_range 0 999_999)))
        (fun (email, numbers) ->
          let otps =
            List.mapi
              (fun i n -> ("Guest" ^ string_of_int i, Printf.sprintf "%06d" n))
              numbers
          in
          let m =
            Page.Mail.otp Lang.en_gb
              ~origin:(Uri.of_string "https://example.com")
              Sign_in email otps
          in
          let links =
            List.filter_map
              (fun line ->
                match String.starts_with ~prefix:"https://" line with
                | true ->
                    Some
                      (Wire.Auth.decode_entered
                         (List.map
                            (fun (k, vs) -> (k, String.concat "" vs))
                            (Uri.query (Uri.of_string line))))
                | false -> None)
              (String.split_on_char '\n' m.text)
          in
          let confirming =
            Page.Mail.otp Lang.en_gb
              ~origin:(Uri.of_string "https://example.com")
              Confirm email otps
          in
          links = List.map (fun (_, c) -> Ok (email, c)) otps
          && (not (contains confirming.text "https://"))
          && List.for_all
               (fun (_, c) -> List.mem c (String.split_on_char '\n' m.text))
               otps);
      property "a session's proof reads back as written" proof (fun p ->
          Wire.Auth.proof_codec.decode (Wire.Auth.proof_codec.encode p) = Ok p);
      case "an older session's key reads as a passkey" (fun () ->
          Check.equal
            ~expected:(Ok (Domain.Auth.Passkey (Domain.Passkey.Id.of_int 12)))
            (Wire.Auth.proof_codec.decode "12"));
      case "a person may ask for three otps an hour" (fun () ->
          let a = Domain.User.Id.of_int 1 and b = Domain.User.Id.of_int 2 in
          let made otps =
            Option.is_some
              (Domain.Otp.make ~now ~user:a ~digest:""
                 (List.filter
                    (fun (c : _ Domain.Otp.t) ->
                      c.user = a && Domain.Otp.recent ~now c)
                    otps))
          in
          let soon = now + Domain.Otp.lifetime in
          let long_ago = now - Domain.Otp.hour in
          Check.all
            [
              Check.holds "with none" (made []);
              Check.holds "with two" (made [ issued a soon; issued a soon ]);
              Check.holds "not with three"
                (not (made [ issued a soon; issued a soon; issued a soon ]));
              Check.holds "with three for someone else"
                (made [ issued b soon; issued b soon; issued b soon ]);
              Check.holds "with three from over an hour ago"
                (made
                   [ issued a long_ago; issued a long_ago; issued a long_ago ]);
            ]);
      case
        "an emailed otp signs in the person it was sent to, once, and they \
         then sign in by email" (fun () ->
          Auth_test.outcome
          @@ Auth_test.with_db (fun db ->
              let* ctx, a, b, email = shared db in
              let* sent = Otps.create ctx ~now ~fresh email in
              let* wrong =
                Lwt.bind
                  (Otps.verify ctx ~now ~matches:(matches "999999") email)
                  refused
              in
              let* person, _ =
                accepted
                  (Otps.verify ctx ~now ~matches:(matches (otp b.id)) email)
              in
              let* again =
                Lwt.bind
                  (Otps.verify ctx ~now ~matches:(matches (otp b.id)) email)
                  refused
              in
              let* reloaded = Repo.User.get ~db b.id in
              let* other = Repo.User.get ~db a.id in
              let* first, _ =
                accepted
                  (Otps.verify ctx ~now ~matches:(matches (otp a.id)) email)
              in
              Lwt_result.return
                (Check.all
                   [
                     Check.equal ~expected:[ a.id; b.id ]
                       (List.sort compare
                          (List.map (fun ((u : Domain.User.t), _) -> u.id) sent));
                     Check.holds "a wrong otp is refused" wrong;
                     Check.equal ~expected:b.id person.id;
                     Check.holds "a used otp is refused" again;
                     Check.holds "who used a otp signs in by email"
                       (reloaded.sign_in = Email);
                     Check.holds "who didn't still signs in by link"
                       (other.sign_in = Link);
                     Check.equal ~expected:a.id first.id;
                   ])));
      case "a otp stops working after five wrong tries, or once it expires"
        (fun () ->
          Auth_test.outcome
          @@ Auth_test.with_db (fun db ->
              let* ctx, a, _, email = shared db in
              let* _ = Otps.create ctx ~now ~fresh email in
              let* () =
                Port.each
                  (fun _ ->
                    Lwt.map
                      (fun _ -> Ok ())
                      (Otps.verify ctx ~now ~matches:(matches "999999") email))
                  (List.init Domain.Otp.attempts Fun.id)
              in
              let* tried =
                Lwt.bind
                  (Otps.verify ctx ~now ~matches:(matches (otp a.id)) email)
                  refused
              in
              let later = now + Domain.Otp.hour in
              let* _ = Otps.create ctx ~now:later ~fresh email in
              let* expired =
                Lwt.bind
                  (Otps.verify ctx
                     ~now:(later + Domain.Otp.lifetime)
                     ~matches:(matches (otp a.id))
                     email)
                  refused
              in
              Lwt_result.return
                (Check.all
                   [
                     Check.holds "five wrong tries end it" tried;
                     Check.holds "ten minutes end it" expired;
                   ])));
      case
        "confirming a otp makes its address the person's email and how they \
         sign in" (fun () ->
          Auth_test.outcome
          @@ Auth_test.with_db (fun db ->
              let* ctx, a, _, _ = shared db in
              let fresh_address =
                Result.get_ok (Domain.Contact.parse_email "new@example.com")
              in
              let* sent = Otps.create_for ctx ~now ~fresh a in
              let* wrong =
                Lwt.bind
                  (Otps.confirm ctx ~now ~matches:(matches "999999") a
                     fresh_address)
                  refused
              in
              let* confirmed =
                accepted
                  (Otps.confirm ctx ~now
                     ~matches:(matches (otp a.id))
                     a fresh_address)
              in
              let* reloaded = Repo.User.get ~db a.id in
              Lwt_result.return
                (Check.all
                   [
                     Check.holds "a otp was sent" (Option.is_some sent);
                     Check.holds "a wrong otp is refused" wrong;
                     Check.holds "the address is theirs"
                       (reloaded.profile.email = Some fresh_address);
                     Check.holds "they sign in by email"
                       (reloaded.sign_in = Email);
                     Check.holds "as returned" (confirmed = reloaded);
                   ])));
      case "nobody is sent more than three otps an hour" (fun () ->
          Auth_test.outcome
          @@ Auth_test.with_db (fun db ->
              let* ctx, _, _, email = shared db in
              let* sent =
                Port.all
                  (fun _ -> Otps.create ctx ~now ~fresh email)
                  (List.init (Domain.Otp.hourly + 1) Fun.id)
              in
              Lwt_result.return
                (Check.equal ~expected:[ 2; 2; 2; 0 ]
                   (List.map List.length sent))));
    ]
