open Petrol
open Petrol.Sqlite3
open Sql
module W = Wire.Form.Model

let table, Expr.[ id; named; event_id; title ] =
  VersionedSchema.declare_table Version.schema ~name:"form"
    Schema.
      [
        field
          ~constraints:[ primary_key ~auto_increment:true () ]
          "id" ~ty:Type.int;
        field "builtin" ~constraints:[ unique () ] ~ty:Type.text;
        field "event_id"
          ~constraints:[ cascade Event.table Event.id ]
          ~ty:Type.int;
        field (W.name Title)
          ~constraints:
            [
              not_null ();
              foreign_key ~table:Text.table ~columns:Expr.[ Text.id ] ();
            ]
          ~ty:Type.int;
      ]
