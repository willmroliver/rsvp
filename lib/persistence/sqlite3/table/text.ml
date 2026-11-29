open Petrol
open Petrol.Sqlite3

let table, Expr.[ id; source ] =
  VersionedSchema.declare_table Version.schema ~name:"text"
    Schema.
      [
        field
          ~constraints:[ primary_key ~auto_increment:true () ]
          "id" ~ty:Type.int;
        field "source" ~constraints:[ not_null () ] ~ty:Type.text;
      ]
