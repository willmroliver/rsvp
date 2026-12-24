open Petrol
open Petrol.Sqlite3
open Sql

let table, Expr.[ id; form_id; position; named; prompt; kind ] =
  VersionedSchema.declare_table Version.schema ~name:"question"
    Schema.
      [
        field
          ~constraints:[ primary_key ~auto_increment:true () ]
          "id" ~ty:Type.int;
        field "form_id"
          ~constraints:[ not_null (); cascade Form.table Form.id ]
          ~ty:Type.int;
        field "position" ~constraints:[ not_null () ] ~ty:Type.int;
        field "builtin" ~ty:Type.text;
        field Wire.Form.Question.Name.prompt
          ~constraints:
            [
              not_null ();
              foreign_key ~table:Text.table ~columns:Expr.[ Text.id ] ();
            ]
          ~ty:Type.int;
        field Wire.Form.Question.Name.kind
          ~constraints:[ not_null () ]
          ~ty:Type.text;
      ]
