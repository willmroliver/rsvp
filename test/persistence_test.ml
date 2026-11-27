open Harness
open Rsvp
open Persistence.Sqlite3
module G = QCheck2.Gen
module Error = Core.Common.Error

let ( let* ) = Lwt_result.bind

let with_db f =
  Lwt_main.run
  @@
  let* db =
    Caqti_lwt_unix.connect ~tweaks_version:(1, 8)
      (Uri.of_string "sqlite3::memory:")
    |> Lwt_result.map_error (fun e -> Error.Backend (Caqti_error.show e))
  in
  let module C = (val db : Caqti_lwt.CONNECTION) in
  let* () =
    Petrol.VersionedSchema.initialise Version.schema db
    |> Lwt_result.map_error (function
      | `Newer_version_than_supported _ -> Error.Backend "newer version"
      | #Caqti_error.t as e -> Error.Backend (Caqti_error.show e))
  in
  Lwt.finalize (fun () -> f db) C.disconnect

let holds = function
  | Ok b -> b
  | Error e -> QCheck2.Test.fail_report (Error.to_string e)

let outcome = function Ok o -> o | Error e -> Fail (Error.to_string e)
let one gen = QCheck2.Gen.generate1 gen
let count = 30

let rsvp_rows db =
  Petrol.Query.select [ Db.Rsvp.user_id ] ~from:Db.Rsvp.table
  |> Petrol.Request.make_many |> Petrol.collect_list db
  |> Lwt_result.map_error (fun e -> Error.Backend (Caqti_error.show e))

let user_without_address =
  G.map (fun (u : _ Domain.User.user) -> { u with address_id = None }) Gen.user

let stored insert get db v =
  let* id = insert ~db v in
  let* got = get ~db id in
  Lwt_result.return (id, got)

let insert_user db = Db.User.Repo.insert ~db (one user_without_address)

let expect_error matches = function
  | Ok _ -> Fail "expected an error"
  | Error e -> if matches e then Pass else Fail (Error.to_string e)

let suite =
  suite "Persistence.Sqlite3"
    [
      property ~count "user insert/get round-trips" ~print:Show.user
        user_without_address (fun u ->
          holds
          @@ with_db (fun db ->
              let* id, got = stored Db.User.Repo.insert Db.User.Repo.get db u in
              Lwt_result.return (got = { u with id })));
      property ~count "user update overwrites every field"
        ~print:Show.(pair user user)
        G.(pair user_without_address user_without_address)
        (fun (a, b) ->
          holds
          @@ with_db (fun db ->
              let* id = Db.User.Repo.insert ~db a in
              let* () = Db.User.Repo.update ~db { b with id } in
              let* got = Db.User.Repo.get ~db id in
              Lwt_result.return (got = { b with id })));
      property ~count "a user's address is persisted" ~print:Show.user Gen.user
        (fun u ->
          holds
          @@ with_db (fun db ->
              let* address_id = Db.Address.Repo.insert ~db (one Gen.address) in
              let u = { u with address_id = Some address_id } in
              let* id, got = stored Db.User.Repo.insert Db.User.Repo.get db u in
              Lwt_result.return (got = { u with id })));
      property ~count "rsvp upsert replaces and round-trips" ~print:Show.rsvp
        Gen.rsvp (fun r ->
          holds
          @@ with_db (fun db ->
              let* user_id = insert_user db in
              let* () =
                Db.Rsvp.Repo.upsert ~db { (one Gen.rsvp) with user_id }
              in
              let* () = Db.Rsvp.Repo.upsert ~db { r with user_id } in
              let* got = Db.Rsvp.Repo.get ~db user_id in
              Lwt_result.return (got = { r with user_id })));
      property ~count "address insert/get round-trips" ~print:Show.address
        Gen.address (fun a ->
          holds
          @@ with_db (fun db ->
              let* id, got =
                stored Db.Address.Repo.insert Db.Address.Repo.get db a
              in
              Lwt_result.return (got = { a with id })));
      case "inserts return fresh ids" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* a = insert_user db in
              let* b = insert_user db in
              Lwt_result.return (Check.holds "ids collided" (a <> b))));
      case "a missing row is Not_found" (fun () ->
          with_db (fun db -> Db.User.Repo.get ~db (Domain.User.Id 42))
          |> expect_error (( = ) Error.Not_found));
      case "pages report the total, not the page size" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* _ = insert_user db in
              let* _ = insert_user db in
              let* _ = insert_user db in
              let* _ = insert_user db in
              let lim = Option.get @@ Core.Common.Listing.Limit.of_int 3 in
              let* page =
                Db.User.Repo.list ~db { Core.Common.Listing.default with lim }
              in
              Lwt_result.return
                (Check.all
                   [
                     Check.equal ~pp:string_of_int ~expected:4 page.total;
                     Check.equal ~pp:string_of_int ~expected:3
                       (List.length page.items);
                   ])));
      case "an rsvp requires an existing user" (fun () ->
          with_db (fun db ->
              Db.Rsvp.Repo.upsert ~db
                { (one Gen.rsvp) with user_id = Domain.User.Id 1 })
          |> expect_error (function Error.Conflict _ -> true | _ -> false));
      case "deleting a user deletes their rsvp" (fun () ->
          outcome
          @@ with_db (fun db ->
              let* user_id = insert_user db in
              let* () =
                Db.Rsvp.Repo.upsert ~db { (one Gen.rsvp) with user_id }
              in
              let* () = Db.User.Repo.delete ~db user_id in
              let* rows = rsvp_rows db in
              Lwt_result.return
                (Check.equal ~pp:string_of_int ~expected:0 (List.length rows))));
    ]
