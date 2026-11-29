open Petrol
open Petrol.Sqlite3
open Sql
module N = Wire.Form.Question.Name

let table, Expr.[ id; form_id; position; named; prompt; kind; options ] =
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
        field N.prompt ~constraints:[ not_null () ] ~ty:Type.text;
        field N.kind ~constraints:[ not_null () ] ~ty:Type.text;
        field N.options ~ty:Type.text;
      ]
