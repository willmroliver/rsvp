open Petrol
open Petrol.Sqlite3
open Sql

let table, Expr.[ album_id; user_id ] =
  VersionedSchema.declare_table Version.schema ~name:"album_user"
    ~since:(VersionedSchema.version [ 1; 0; 9 ])
    ~constraints:[ Schema.table_primary_key [ "album_id"; "user_id" ] ]
    Schema.
      [
        field "album_id"
          ~constraints:[ not_null (); cascade Album.table Album.id ]
          ~ty:Type.int;
        field "user_id"
          ~constraints:
            [
              not_null ();
              foreign_key ~table:User.table ~columns:Expr.[ User.id ] ();
            ]
          ~ty:Type.int;
      ]
