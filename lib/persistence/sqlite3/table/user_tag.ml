open Petrol
open Petrol.Sqlite3
open Sql

let table, Expr.[ user_id; tag_id ] =
  VersionedSchema.declare_table Version.schema ~name:"user_tag"
    ~since:(VersionedSchema.version [ 1; 0; 14 ])
    ~constraints:[ Schema.table_primary_key [ "user_id"; "tag_id" ] ]
    Schema.
      [
        field "user_id"
          ~constraints:[ not_null (); cascade User.table User.id ]
          ~ty:Type.int;
        field "tag_id"
          ~constraints:[ not_null (); cascade Tag.table Tag.id ]
          ~ty:Type.int;
      ]
