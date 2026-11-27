open Petrol

let tables = [ Db.Address.table; Db.User.table; Db.Rsvp.table ]

let run uri =
  let open Lwt_result.Syntax in
  let* conn = Caqti_lwt_unix.connect @@ Uri.of_string uri in
  VersionedSchema.initialise Version.schema conn
