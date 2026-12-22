open Petrol
open Petrol.Sqlite3
open Sql

let table, Expr.[ mail_id; album_id ] =
  VersionedSchema.declare_table Version.schema ~name:"mail_album"
    ~since:(VersionedSchema.version [ 1; 0; 11 ])
    ~constraints:[ Schema.table_primary_key [ "mail_id"; "album_id" ] ]
    Schema.
      [
        field "mail_id"
          ~constraints:[ not_null (); cascade Mail.table Mail.id ]
          ~ty:Type.int;
        field "album_id"
          ~constraints:
            [
              not_null ();
              foreign_key ~table:Album.table ~columns:Expr.[ Album.id ] ();
            ]
          ~ty:Type.int;
      ]
