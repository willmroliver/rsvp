open Petrol

let tables =
  Db.
    [
      Household.table;
      Household.guests;
      Household.invitations;
      Event.table;
      Form.table;
      Form.questions;
      Response.responses;
      Response.answers_table;
      Session.table;
    ]

let uri () =
  Option.value ~default:"sqlite3:./data/db.sqlite3" (Sys.getenv_opt "DB")

let connect uri =
  let open Lwt_result.Syntax in
  let* conn =
    Caqti_lwt_unix.connect ~tweaks_version:(1, 8) (Uri.of_string uri)
    |> Lwt_result.map_error Caqti_error.show
  in
  let* () =
    VersionedSchema.initialise Version.schema conn
    |> Lwt_result.map_error (function
      | `Newer_version_than_supported _ -> "database is newer than this build"
      | #Caqti_error.t as e -> Caqti_error.show e)
  in
  let+ () =
    Db.Builtin.ensure ~db:conn
    |> Lwt_result.map_error Core.Common.Error.to_string
  in
  conn
