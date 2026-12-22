open Petrol
open Petrol.Sqlite3
open Sql

let table, Expr.[ album_id; form_id ] =
  VersionedSchema.declare_table Version.schema ~name:"album_form"
    ~since:(VersionedSchema.version [ 1; 0; 9 ])
    ~constraints:[ Schema.table_primary_key [ "album_id"; "form_id" ] ]
    Schema.
      [
        field "album_id"
          ~constraints:[ not_null (); cascade Album.table Album.id ]
          ~ty:Type.int;
        field "form_id"
          ~constraints:
            [
              not_null ();
              foreign_key ~table:Form.table ~columns:Expr.[ Form.id ] ();
            ]
          ~ty:Type.int;
      ]
