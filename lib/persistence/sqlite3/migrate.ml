open Petrol

module Context = struct
  type db = Caqti_lwt.connection
  type t = { db : db }
end

module Builtin = Core.Builtin.Make (Context) (Stores)

let context db : Context.t = { db }

let connect uri =
  let open Lwt_result.Syntax in
  let* conn =
    Caqti_lwt_unix.connect ~tweaks_version:(1, 8) uri
    |> Lwt_result.map_error Caqti_error.show
  in
  let* _ =
    Sql.value conn Caqti_type.string "PRAGMA journal_mode = WAL"
    |> Lwt_result.map_error Platform.Service.Error.to_string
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
