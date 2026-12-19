open Petrol
open Petrol.Sqlite3
open Sql

let table, Expr.[ mail_id; event_id ] =
  VersionedSchema.declare_table Version.schema ~name:"mail_event"
    ~since:(VersionedSchema.version [ 1; 0; 4 ])
    ~constraints:[ Schema.table_primary_key [ "mail_id"; "event_id" ] ]
    Schema.
      [
        field "mail_id"
          ~constraints:[ not_null (); cascade Mail.table Mail.id ]
          ~ty:Type.int;
        field "event_id"
          ~constraints:
            [
              not_null ();
              foreign_key ~table:Event.table ~columns:Expr.[ Event.id ] ();
            ]
          ~ty:Type.int;
      ]
