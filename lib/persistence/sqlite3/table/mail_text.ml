open Petrol
open Petrol.Sqlite3
open Sql

let table, Expr.[ mail_id; text_id ] =
  VersionedSchema.declare_table Version.schema ~name:"mail_text"
    ~since:(VersionedSchema.version [ 1; 0; 4 ])
    ~constraints:[ Schema.table_primary_key [ "mail_id"; "text_id" ] ]
    Schema.
      [
        field "mail_id"
          ~constraints:[ not_null (); cascade Mail.table Mail.id ]
          ~ty:Type.int;
        field "text_id"
          ~constraints:
            [
              not_null ();
              foreign_key ~table:Text.table ~columns:Expr.[ Text.id ] ();
            ]
          ~ty:Type.int;
      ]
