open Petrol
open Petrol.Sqlite3
open Sql

let table, Expr.[ id; household_id ] =
  VersionedSchema.declare_table Version.schema ~name:"auth_link"
    Schema.
      [
        field
          ~constraints:[ primary_key ~auto_increment:true () ]
          "id" ~ty:Type.int;
        field "household_id"
          ~constraints:[ not_null (); cascade Household.table Household.id ]
          ~ty:Type.int;
      ]
