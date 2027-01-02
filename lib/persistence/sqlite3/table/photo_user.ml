open Petrol
open Petrol.Sqlite3
open Sql

let table, Expr.[ photo_id; user_id ] =
  VersionedSchema.declare_table Version.schema ~name:"photo_user"
    ~since:(VersionedSchema.version [ 1; 0; 15 ])
    ~constraints:[ Schema.table_primary_key [ "photo_id"; "user_id" ] ]
    Schema.
      [
        field "photo_id"
          ~constraints:[ not_null (); cascade Photo.table Photo.id ]
          ~ty:Type.int;
        field "user_id"
          ~constraints:[ not_null (); cascade User.table User.id ]
          ~ty:Type.int;
      ]
