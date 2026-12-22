open Petrol
open Petrol.Sqlite3
open Sql

let table, Expr.[ user_id; question_id; photo_id ] =
  VersionedSchema.declare_table Version.schema ~name:"answer_photo"
    ~since:(VersionedSchema.version [ 1; 0; 12 ])
    ~constraints:
      [ Schema.table_primary_key [ "user_id"; "question_id"; "photo_id" ] ]
    Schema.
      [
        field "user_id"
          ~constraints:[ not_null (); cascade User.table User.id ]
          ~ty:Type.int;
        field "question_id"
          ~constraints:[ not_null (); cascade Question.table Question.id ]
          ~ty:Type.int;
        field "photo_id"
          ~constraints:[ not_null (); cascade Photo.table Photo.id ]
          ~ty:Type.int;
      ]
