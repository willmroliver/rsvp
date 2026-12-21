open Petrol
open Petrol.Sqlite3
open Sql

let table, Expr.[ mail_id; form_id ] =
  VersionedSchema.declare_table Version.schema ~name:"mail_form"
    ~since:(VersionedSchema.version [ 1; 0; 7 ])
    ~constraints:[ Schema.table_primary_key [ "mail_id"; "form_id" ] ]
    Schema.
      [
        field "mail_id"
          ~constraints:[ not_null (); cascade Mail.table Mail.id ]
          ~ty:Type.int;
        field "form_id"
          ~constraints:
            [
              not_null ();
              foreign_key ~table:Form.table ~columns:Expr.[ Form.id ] ();
            ]
          ~ty:Type.int;
      ]
