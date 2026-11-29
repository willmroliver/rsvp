open Petrol
open Petrol.Sqlite3
open Sql

let table, Expr.[ id; question_id; position; key; label ] =
  VersionedSchema.declare_table Version.schema ~name:"choice"
    Schema.
      [
        field
          ~constraints:[ primary_key ~auto_increment:true () ]
          "id" ~ty:Type.int;
        field "question_id"
          ~constraints:[ not_null (); cascade Question.table Question.id ]
          ~ty:Type.int;
        field "position" ~constraints:[ not_null () ] ~ty:Type.int;
        field "key" ~ty:Type.text;
        field "label"
          ~constraints:
            [
              not_null ();
              foreign_key ~table:Text.table ~columns:Expr.[ Text.id ] ();
            ]
          ~ty:Type.int;
      ]
