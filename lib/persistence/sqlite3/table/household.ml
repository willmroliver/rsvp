open Petrol
open Petrol.Sqlite3
open Sql
module H = Wire.Household.Model
module L = Wire.Address.Model

let table, Expr.[ id; name; line_1; line_2; city; country; post_code ] =
  VersionedSchema.declare_table Version.schema ~name:"household"
    ~migrations:
      [
        ( VersionedSchema.version [ 1; 0; 3 ],
          [
            Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit)
              "ALTER TABLE household DROP COLUMN seats";
          ] );
      ]
    Schema.
      [
        field
          ~constraints:[ primary_key ~auto_increment:true () ]
          "id" ~ty:Type.int;
        field (H.name Name) ~ty:Type.text;
        field (L.name Line1) ~ty:Type.text;
        field (L.name Line2) ~ty:Type.text;
        field (L.name City) ~ty:Type.text;
        field (L.name Country) ~ty:Type.text;
        field (L.name PostCode) ~ty:Type.text;
      ]
