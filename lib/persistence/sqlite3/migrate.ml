open Petrol

module Context = struct
  type db = Caqti_lwt.connection

  type t = {
    db : db;
    log : 'a. ('a, Format.formatter, unit, unit) format4 -> 'a;
  }
end

module Builtin = Core.Builtin.Make (Context) (Stores)

let context db : Context.t =
  { db; log = (fun fmt -> Format.ifprintf Format.std_formatter fmt) }

let tables =
  Table.
    [
      Household.table;
      User.table;
      Invitation.table;
      Event.table;
      Form.table;
      Question.table;
      Response.table;
      Answer.table;
      Link.table;
      Link_user.table;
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
    Builtin.ensure (context conn)
    |> Lwt_result.map_error Platform.Service.Error.to_string
  in
  conn
