open Petrol
open Petrol.Sqlite3
open Sql

let table, Expr.[ mail_id; photo_id ] =
  VersionedSchema.declare_table Version.schema ~name:"mail_photo"
    ~since:(VersionedSchema.version [ 1; 0; 10 ])
    ~constraints:[ Schema.table_primary_key [ "mail_id"; "photo_id" ] ]
    Schema.
      [
        field "mail_id"
          ~constraints:[ not_null (); cascade Mail.table Mail.id ]
          ~ty:Type.int;
        field "photo_id"
          ~constraints:
            [
              not_null ();
              foreign_key ~table:Photo.table ~columns:Expr.[ Photo.id ] ();
            ]
          ~ty:Type.int;
      ]
