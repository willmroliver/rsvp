open Harness
open Persistence.Sqlite3
module G = QCheck2.Gen
module Lists = Proof.Lists
module Error = Port.Error
open Lwt_result.Syntax
module Users = Core.Admin.Users.Make (Migrate.Context) (Stores)

let ids (h : Domain.Household.t) =
  List.map (fun (u : Domain.User.t) -> u.id) (Lists.to_list h.users)

let with_db f =
  Lwt_main.run
  @@
  let* db =
    Migrate.connect (Uri.of_string "sqlite3::memory:")
    |> Lwt_result.map_error (fun e -> Error.Backend e)
  in
  f db

let outcome = function Ok o -> o | Error e -> Fail (Error.to_string e)

let household db n =
  let* id = Repo.Households.insert ~db (G.generate1 Gen.profile) in
  let* h = Repo.Households.get ~db id in
  let* () =
    Port.each
      (fun _ ->
        Lwt_result.map ignore
          (Repo.Households.join ~db
             (Domain.Household.join h (G.generate1 Gen.profile))
             []))
      (List.init (n - 1) Fun.id)
  in
  Repo.Households.get ~db id

let suite =
  suite "Auth"
    [
      property "a link covers only users of its own household" Gen.household
        (fun h ->
          Option.is_some (Domain.Auth.make h ~links:[] (ids h))
          && Option.is_none
               (Domain.Auth.make h ~links:[]
                  (Domain.User.Id.of_int 999 :: ids h))
          && Option.is_none (Domain.Auth.make h ~links:[] []));
      property "a link has its people's language only when they all share it"
        Gen.household (fun h ->
          match Domain.Auth.make h ~links:[] (ids h) with
          | None -> false
          | Some l -> (
              let spoken =
                List.map
                  (fun (u : Domain.User.t) -> u.profile.language)
                  (Lists.to_list l.users)
              in
              match Domain.Auth.language l with
              | Some language -> List.for_all (( = ) language) spoken
              | None -> List.exists (( <> ) (List.hd spoken)) spoken));
      property "a token signs in as its link and nothing else"
        G.(int_range 1 100_000)
        (fun n ->
          let id = Domain.Auth.Id.of_int n in
          let config = Config_test.config in
          let link = Handler.Common.auth_link in
          let token = Handler.Common.token config link id in
          let other =
            Handler.Common.token config link (Domain.Auth.Id.of_int (n + 1))
          in
          let forged =
            Wire.Auth.id_codec.encode id
            ^ "-"
            ^ List.nth (String.split_on_char '-' other) 1
          in
          Handler.Common.of_token config link token = Some id
          && Handler.Common.of_token config link forged = None
          && Handler.Common.of_token config link (token ^ "0") = None);
      property "a calendar token names its user, through its route, and no link"
        G.(int_range 1 100_000)
        (fun n ->
          let config = Config_test.config in
          let calendar = Handler.Common.calendar_user in
          let link = Handler.Common.auth_link in
          let token =
            Handler.Common.token config calendar (Domain.User.Id.of_int n)
          in
          let segment =
            List.nth
              (String.split_on_char '/'
                 (Path.to_string (Path.link Path.calendar token)))
              2
          in
          Option.bind
            (Path.parse Path.calendar (Fun.const segment))
            (Handler.Common.of_token config calendar)
          = Some (Domain.User.Id.of_int n)
          && Handler.Common.of_token config link token = None
          && Handler.Common.of_token config calendar
               (Handler.Common.token config link (Domain.Auth.Id.of_int n))
             = None);
      case "an admin can make and unmake others but not unmake themselves"
        (fun () ->
          outcome
          @@ with_db (fun db ->
              let ctx = Migrate.context db in
              let* h = household db 2 in
              let a = List.hd (ids h) and b = List.nth (ids h) 1 in
              let admin u (h : Domain.Household.t) =
                List.exists
                  (fun (x : Domain.User.t) -> x.id = u && x.role = Admin)
                  (Lists.to_list h.users)
              in
              let* _ = Users.promote ctx ~access:(Gen.admin a) b in
              let* promoted = Repo.Households.get ~db h.id in
              let* self =
                Lwt.map Result.ok (Users.demote ctx ~access:(Gen.admin b) b)
              in
              let* _ = Users.demote ctx ~access:(Gen.admin a) b in
              let* demoted = Repo.Households.get ~db h.id in
              Lwt_result.return
                (Check.all
                   [
                     Check.holds "not promoted" (admin b promoted);
                     Check.holds "demoted themselves" (Result.is_error self);
                     Check.holds "not demoted" (not (admin b demoted));
                   ])));
      case "a user can be on only one link" (fun () ->
          with_db (fun db ->
              let* h = household db 2 in
              let link users =
                Option.get (Domain.Auth.make h ~links:[] users)
              in
              let* _ = Repo.Links.insert ~db (link (ids h)) in
              Repo.Links.insert ~db (link [ List.hd (ids h) ]))
          |> function
          | Ok _ -> Fail "the second link was accepted"
          | Error _ -> Pass);
      case "each user comes with the link they're on, if any" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* h = household db 3 in
              let on, off =
                (List.filteri (fun i _ -> i < 2) (ids h), List.nth (ids h) 2)
              in
              let* id =
                Repo.Links.insert ~db
                  (Option.get (Domain.Auth.make h ~links:[] on))
              in
              let* people = Repo.Links.of_users ~db (ids h) in
              let* unlinked = Repo.Links.unlinked ~db in
              Lwt_result.return
                (Check.all
                   [
                     Check.equal
                       ~expected:
                         (List.map (fun u -> (u, Some id)) on @ [ (off, None) ])
                       (List.map
                          (fun ((u : Domain.User.t), (l : _ option)) ->
                            ( u.id,
                              Option.map
                                (fun (l : _ Domain.Auth.link) -> l.id)
                                l ))
                          people);
                     Check.equal ~expected:[ off ] unlinked;
                   ])));
      case "removing a user takes them off their link" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* h = household db 2 in
              let* id =
                Repo.Links.insert ~db
                  (Option.get (Domain.Auth.make h ~links:[] (ids h)))
              in
              let* () = Repo.User.delete ~db (List.hd (ids h)) in
              let* l = Repo.Links.get ~db id in
              Lwt_result.return
                (Check.equal
                   ~expected:(List.tl (ids h))
                   (List.map
                      (fun (u : Domain.User.t) -> u.id)
                      (Lists.to_list l.users)))));
      case "a link whose only person is removed no longer exists" (fun () ->
          with_db (fun db ->
              let* h = household db 2 in
              let first = List.hd (ids h) in
              let* id =
                Repo.Links.insert ~db
                  (Option.get (Domain.Auth.make h ~links:[] [ first ]))
              in
              let* () = Repo.User.delete ~db first in
              Repo.Links.get ~db id)
          |> function
          | Error Error.Not_found -> Pass
          | Ok _ -> Fail "the empty link was still found"
          | Error e -> Fail (Error.to_string e));
      case "an rsvp through one link leaves the other link's replies alone"
        (fun () ->
          outcome
          @@ with_db (fun db ->
              let* e = Repo.Events.insert ~db (G.generate1 Gen.event) in
              let* h = household db 2 in
              let* () = Repo.Event_users.insert ~db (ids h) e in
              let a, b = (List.hd (ids h), List.nth (ids h) 1) in
              let reply user status =
                let* events = Repo.Event_users.of_users ~db [ user ] in
                let replies, answers =
                  Wire.Event.responses events
                    [ (Wire.Event.response_name user e, status) ]
                  |> Result.get_ok
                in
                Repo.Event_users.update ~db replies answers
              in
              let* () = reply a "accepted" in
              let* () = reply b "declined" in
              let* events = Repo.Event_users.of_users ~db (ids h) in
              Lwt_result.return
                (Check.equal
                   ~expected:
                     [ (a, Some Domain.Event.Accepted); (b, Some Declined) ]
                   (List.map
                      (fun (r : Domain.Event.user) -> (r.user.id, r.response))
                      events))));
      property ~count:20
        "an address finds each linked person with it, whatever its case"
        G.(pair Gen.email_string Gen.email_string)
        (fun (shared, other) ->
          QCheck2.assume (shared <> other);
          let parse s = Result.get_ok (Domain.Contact.parse_email s) in
          let found =
            with_db (fun db ->
                let* h = household db 3 in
                let a, b, c =
                  match Lists.to_list h.users with
                  | [ a; b; c ] -> (a, b, c)
                  | _ -> failwith "expected three users"
                in
                let* () =
                  Port.each
                    (fun ((u : Domain.User.t), e) ->
                      Repo.User.update ~db u.id
                        { u.profile with email = Some (parse e) })
                    [ (a, shared); (b, shared); (c, other) ]
                in
                let module C = (val db : Caqti_lwt.CONNECTION) in
                let* () =
                  C.exec
                    Caqti_request.Infix.(
                      (Caqti_type.int ->. Caqti_type.unit)
                        "UPDATE user SET email = upper(email) WHERE id = ?")
                    (Domain.User.Id.to_int c.id)
                  |> Lwt_result.map_error (fun e ->
                      Error.Backend (Caqti_error.show e))
                in
                let* l =
                  Repo.Links.insert ~db
                    (Option.get (Domain.Auth.make h ~links:[] [ a.id; c.id ]))
                in
                let ids =
                  List.map
                    (fun ((u : Domain.User.t), (k : _ Domain.Auth.link)) ->
                      (u.id, k.id))
                in
                let* shared =
                  Repo.Links.of_email ~db
                    (parse (String.uppercase_ascii shared))
                in
                let* other = Repo.Links.of_email ~db (parse other) in
                Lwt_result.return
                  ((ids shared, ids other), ([ (a.id, l) ], [ (c.id, l) ])))
          in
          match found with
          | Ok (got, expected) -> got = expected
          | Error e -> QCheck2.Test.fail_report (Error.to_string e));
      property "a user already on one link cannot join another" Gen.household
        (fun h ->
          let first = List.hd (ids h) in
          let taken = Option.get (Domain.Auth.make h ~links:[] [ first ]) in
          let saved = Domain.Auth.with_id (Domain.Auth.Id.of_int 1) taken in
          Option.is_none (Domain.Auth.make h ~links:[ saved ] [ first ])
          && (not
                (List.exists
                   (fun (u : Domain.User.t) -> u.id = first)
                   (Domain.Auth.unlinked h [ saved ])))
          && Option.is_some
               (Domain.Auth.rescope h ~links:[ saved ] saved [ first ]));
    ]
