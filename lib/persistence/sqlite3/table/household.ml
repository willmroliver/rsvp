open Petrol
open Petrol.Sqlite3
open Sql
module H = Wire.Household.Model
module L = Wire.Address.Model

let table, Expr.[ id; name; seats; line_1; line_2; city; country; post_code ] =
  VersionedSchema.declare_table Version.schema ~name:"household"
    Schema.
      [
        field
          ~constraints:[ primary_key ~auto_increment:true () ]
          "id" ~ty:Type.int;
        field (H.name Name) ~ty:Type.text;
        field (H.name Seats) ~constraints:[ not_null () ] ~ty:Type.int;
        field (L.name Line1) ~ty:Type.text;
        field (L.name Line2) ~ty:Type.text;
        field (L.name City) ~ty:Type.text;
        field (L.name Country) ~ty:Type.text;
        field (L.name PostCode) ~ty:Type.text;
      ]
