open Petrol
open Petrol.Sqlite3
open Sql
module D = Domain
module Errors = Platform.Encoding.Error

let table, Expr.[ user_id; event_id; status ] =
  VersionedSchema.declare_table Version.schema ~name:"response"
    ~constraints:[ Schema.table_primary_key [ "user_id"; "event_id" ] ]
    Schema.
      [
        field "user_id"
          ~constraints:[ not_null (); cascade User.table User.id ]
          ~ty:Type.int;
        field "event_id"
          ~constraints:[ not_null (); cascade Event.table Event.id ]
          ~ty:Type.int;
        field "status" ~constraints:[ not_null () ] ~ty:Type.text;
      ]

let decode (u, (e, (v, ()))) =
  Wire.Rsvp.status_codec.decode v
  |> Result.map (fun status ->
      ({ user = D.User.Id u; event = D.Event.Id e; status } : D.Rsvp.response))
  |> Result.map_error (fun m -> Errors.one "status" (Invalid m))

let select () = Query.select Expr.[ user_id; event_id; status ] ~from:table
let all ~db = select () |> collect db decode

let of_users ~db users =
  select () |> Query.where Expr.(in_ user_id users) |> collect db decode

let delete_of_user ~db u =
  Query.delete ~from:table
  |> Query.where Expr.(user_id = i (D.User.id_to_int u))
  |> exec db

let prune ~db ~users ~invited =
  Query.delete ~from:table
  |> Query.where Expr.(in_ user_id users && not (in_ event_id invited))
  |> exec db

let insert ~db (r : D.Rsvp.response) =
  Query.insert ~table
    ~values:
      Expr.
        [
          user_id := i (D.User.id_to_int r.user);
          event_id := i (D.Event.id_to_int r.event);
          status := s (Wire.Rsvp.status_codec.encode r.status);
        ]
  |> exec db
