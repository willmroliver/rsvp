open Petrol
open Petrol.Sqlite3
open Sql

let table, Expr.[ user_id; question_id; choice; value ] =
  VersionedSchema.declare_table Version.schema ~name:"answer"
    Schema.
      [
        field "user_id"
          ~constraints:[ not_null (); cascade User.table User.id ]
          ~ty:Type.int;
        field "question_id"
          ~constraints:[ not_null (); cascade Question.table Question.id ]
          ~ty:Type.int;
        field "choice"
          ~constraints:[ cascade Choice.table Choice.id ]
          ~ty:Type.int;
        field "value" ~ty:Type.text;
      ]
