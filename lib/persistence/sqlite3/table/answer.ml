open Petrol
open Petrol.Sqlite3
open Sql

let table, Expr.[ user_id; question_id; value ] =
  VersionedSchema.declare_table Version.schema ~name:"answer"
    ~constraints:[ Schema.table_primary_key [ "user_id"; "question_id" ] ]
    Schema.
      [
        field "user_id"
          ~constraints:[ not_null (); cascade User.table User.id ]
          ~ty:Type.int;
        field "question_id"
          ~constraints:[ not_null (); cascade Question.table Question.id ]
          ~ty:Type.int;
        field "value" ~constraints:[ not_null () ] ~ty:Type.text;
      ]
