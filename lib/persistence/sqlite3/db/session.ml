open Petrol
open Petrol.Sqlite3

let table, Expr.[ _; _; _; _ ] =
  VersionedSchema.declare_table Version.schema ~name:"dream_session"
    Schema.
      [
        field "id" ~constraints:[ primary_key () ] ~ty:Type.text;
        field "label" ~constraints:[ not_null () ] ~ty:Type.text;
        field "expires_at" ~constraints:[ not_null () ] ~ty:Type.real;
        field "payload" ~constraints:[ not_null () ] ~ty:Type.text;
      ]
