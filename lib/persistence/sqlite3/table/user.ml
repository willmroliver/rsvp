open Petrol
open Petrol.Sqlite3
open Sql
module W = Wire.User.Model

let ( table,
      Expr.[ id; household_id; admin; first_name; last_name; email; mobile ] ) =
  VersionedSchema.declare_table Version.schema ~name:"user"
    Schema.
      [
        field
          ~constraints:[ primary_key ~auto_increment:true () ]
          "id" ~ty:Type.int;
        field "household_id"
          ~constraints:[ not_null (); cascade Household.table Household.id ]
          ~ty:Type.int;
        field "admin" ~constraints:[ not_null () ] ~ty:Type.bool;
        field (W.name FirstName) ~constraints:[ not_null () ] ~ty:Type.text;
        field (W.name LastName) ~constraints:[ not_null () ] ~ty:Type.text;
        field (W.name Email) ~ty:Type.text;
        field (W.name Mobile) ~ty:Type.text;
      ]
