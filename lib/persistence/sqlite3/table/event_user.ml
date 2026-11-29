open Petrol
open Petrol.Sqlite3
open Sql

let table, Expr.[ user_id; event_id; response ] =
  VersionedSchema.declare_table Version.schema ~name:"event_user"
    ~constraints:[ Schema.table_primary_key [ "user_id"; "event_id" ] ]
    Schema.
      [
        field "user_id"
          ~constraints:[ not_null (); cascade User.table User.id ]
          ~ty:Type.int;
        field "event_id"
          ~constraints:[ not_null (); cascade Event.table Event.id ]
          ~ty:Type.int;
        field "response" ~ty:Type.text;
      ]
