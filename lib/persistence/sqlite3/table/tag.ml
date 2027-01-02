open Petrol
open Petrol.Sqlite3
open Sql

let table, Expr.[ id; name ] =
  VersionedSchema.declare_table Version.schema ~name:"tag"
    ~since:(VersionedSchema.version [ 1; 0; 14 ])
    Schema.
      [
        field
          ~constraints:[ primary_key ~auto_increment:true () ]
          "id" ~ty:Type.int;
        field (Wire.Tag.Model.name Name)
          ~constraints:[ not_null () ]
          ~ty:Type.text;
      ]
