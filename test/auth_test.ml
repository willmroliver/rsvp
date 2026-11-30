open Harness
open Rsvp
open Persistence.Sqlite3
module G = QCheck2.Gen
module D = Domain
module Lists = Platform.Proof.Lists
module Error = Platform.Service.Error

let ( let* ) = Lwt_result.bind

module Users = Core.Admin.Users (Migrate.Context) (Stores)

let ids (h : D.Household.t) =
  List.map (fun (u : _ D.User.t) -> u.id) (Lists.to_list h.users)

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
  let* id = Repo.Households.create ~db (G.generate1 Gen.user) in
  let* h = Repo.Households.get ~db id in
  let* h =
    Lwt.return
      (Option.to_result ~none:(Error.Conflict "seats")
         (D.Household.update h { h.settings with seats = Gen.seats n }))
  in
  let* () = Repo.Households.update ~db h in
  let* () =
    Persistence.Sqlite3.Sql.each
      (fun _ ->
        let* h = Repo.Households.get ~db id in
        match D.Household.join h (G.generate1 Gen.user) with
        | Some j -> Lwt_result.map ignore (Repo.Households.join ~db j [])
        | None -> Lwt_result.fail (Error.Conflict "full"))
      (List.init (n - 1) Fun.id)
  in
  Repo.Households.get ~db id

let suite =
  suite "Auth"
    [
      property "a link covers only users of its own household" Gen.household
        (fun h ->
          Option.is_some (D.Auth.make h ~links:[] (ids h))
          && Option.is_none (D.Auth.make h ~links:[] (D.User.Id 999 :: ids h))
          && Option.is_none (D.Auth.make h ~links:[] []));
      property "a household narrowed to some users holds exactly them"
        Gen.household (fun h ->
          let some = [ List.hd (ids h) ] in
          match D.Household.only h some with
          | Some only -> ids only = some && only.id = h.id
          | None -> false);
      property "a token signs in as its link and nothing else"
        G.(int_range 1 100_000)
        (fun n ->
          let id = D.Auth.Id n in
          let token = Handler.Common.token Config_test.config id in
          let other =
            Handler.Common.token Config_test.config (D.Auth.Id (n + 1))
          in
          let forged =
            Wire.Auth.id_codec.encode id
            ^ "-"
            ^ List.nth (String.split_on_char '-' other) 1
          in
          Handler.Common.link_of Config_test.config token = Some id
          && Handler.Common.link_of Config_test.config forged = None
          && Handler.Common.link_of Config_test.config (token ^ "0") = None);
      property "a calendar token names its user, through its route, and no link"
        G.(int_range 1 100_000)
        (fun n ->
          let config = Config_test.config in
          let token = Handler.Common.calendar_token config (D.User.Id n) in
          let segment =
            List.nth
              (String.split_on_char '/'
                 (Path.to_string (Path.link Path.calendar token)))
              2
          in
          Option.bind
            (Path.parse Path.calendar (Fun.const segment))
            (Handler.Common.user_of config)
          = Some (D.User.Id n)
          && Handler.Common.link_of config token = None
          && Handler.Common.user_of config
               (Handler.Common.token config (D.Auth.Id n))
             = None);
      case "an admin can make and unmake others but not unmake themselves"
        (fun () ->
          outcome
          @@ with_db (fun db ->
              let ctx = Migrate.context db in
              let* h = household db 2 in
              let a = List.hd (ids h) and b = List.nth (ids h) 1 in
              let admin u (h : D.Household.t) =
                List.exists
                  (fun (x : _ D.User.t) -> x.id = u && x.admin)
                  (Lists.to_list h.users)
              in
              let* _ = Users.promote ctx b in
              let* promoted = Repo.Households.get ~db h.id in
              let* self = Lwt.map Result.ok (Users.demote ctx ~by:b b) in
              let* _ = Users.demote ctx ~by:a b in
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
              let link users = Option.get (D.Auth.make h ~links:[] users) in
              let* _ = Repo.Links.insert ~db (link (ids h)) in
              Repo.Links.insert ~db (link [ List.hd (ids h) ]))
          |> function
          | Ok _ -> Fail "the second link was accepted"
          | Error _ -> Pass);
      case "removing a user takes them off their link" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* h = household db 2 in
              let* id =
                Repo.Links.insert ~db
                  (Option.get (D.Auth.make h ~links:[] (ids h)))
              in
              let* () = Repo.User.delete ~db (List.hd (ids h)) in
              let* l = Repo.Links.get ~db id in
              Lwt_result.return
                (Check.equal
                   ~expected:(List.tl (ids h))
                   (List.map
                      (fun (u : _ D.User.t) -> u.id)
                      (Lists.to_list l.users)))));
      case "a link whose only person is removed no longer exists" (fun () ->
          with_db (fun db ->
              let* h = household db 2 in
              let first = List.hd (ids h) in
              let* id =
                Repo.Links.insert ~db
                  (Option.get (D.Auth.make h ~links:[] [ first ]))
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
              let* () = Repo.Event_users.replace ~db (ids h) [ e ] in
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
                   ~expected:[ (a, Some D.Event.Accepted); (b, Some Declined) ]
                   (List.map
                      (fun (r : D.Event.user) -> (r.user.id, r.response))
                      events))));
      property ~count:20
        "an address finds each linked person with it, whatever its case"
        G.(pair Gen.email_string Gen.email_string)
        (fun (shared, other) ->
          QCheck2.assume (shared <> other);
          let parse s = Result.get_ok (D.Contact.parse_email s) in
          let found =
            with_db (fun db ->
                let* h = household db 3 in
                let a, b, c =
                  match Lists.to_list h.users with
                  | [ a; b; c ] -> (a, b, c)
                  | _ -> failwith "expected three users"
                in
                let* () =
                  Sql.each
                    (fun ((u : _ D.User.t), e) ->
                      Repo.User.update ~db { u with email = Some (parse e) })
                    [ (a, shared); (b, shared); (c, other) ]
                in
                let module C = (val db : Caqti_lwt.CONNECTION) in
                let* () =
                  C.exec
                    Caqti_request.Infix.(
                      (Caqti_type.int ->. Caqti_type.unit)
                        "UPDATE user SET email = upper(email) WHERE id = ?")
                    (D.User.id_to_int c.id)
                  |> Lwt_result.map_error (fun e ->
                      Error.Backend (Caqti_error.show e))
                in
                let* l =
                  Repo.Links.insert ~db
                    (Option.get (D.Auth.make h ~links:[] [ a.id; c.id ]))
                in
                let ids =
                  List.map (fun ((u : _ D.User.t), (k : _ D.Auth.link)) ->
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
          let taken = Option.get (D.Auth.make h ~links:[] [ first ]) in
          let saved = D.Auth.with_id (D.Auth.Id 1) taken in
          Option.is_none (D.Auth.make h ~links:[ saved ] [ first ])
          && (not
                (List.exists
                   (fun (u : _ D.User.t) -> u.id = first)
                   (D.Auth.unlinked h [ saved ])))
          && Option.is_some (D.Auth.rescope h ~links:[ saved ] saved [ first ]));
    ]
