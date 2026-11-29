open Petrol
open Petrol.Sqlite3
open Sql

let table, Expr.[ text_id; language; value; stale ] =
  VersionedSchema.declare_table Version.schema ~name:"translation"
    ~constraints:[ Schema.table_primary_key [ "text_id"; "language" ] ]
    Schema.
      [
        field "text_id"
          ~constraints:[ not_null (); cascade Text.table Text.id ]
          ~ty:Type.int;
        field "language" ~constraints:[ not_null () ] ~ty:Type.text;
        field "value" ~constraints:[ not_null () ] ~ty:Type.text;
        field "stale" ~constraints:[ not_null () ] ~ty:Type.bool;
      ]
