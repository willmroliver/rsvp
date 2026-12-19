open Petrol
open Petrol.Sqlite3

let table, Expr.[ hook; mail_id ] =
  VersionedSchema.declare_table Version.schema ~name:"hook"
    ~since:(VersionedSchema.version [ 1; 0; 4 ])
    Schema.
      [
        field "hook" ~constraints:[ primary_key () ] ~ty:Type.text;
        field "mail_id"
          ~constraints:
            [
              not_null ();
              foreign_key ~table:Mail.table ~columns:Expr.[ Mail.id ] ();
            ]
          ~ty:Type.int;
      ]
