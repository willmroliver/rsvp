open Petrol
open Petrol.Sqlite3
open Sql

let ( table,
      Expr.
        [
          id;
          title;
          starts;
          ends;
          venue;
          line_1;
          line_2;
          city;
          country;
          post_code;
          description;
        ] ) =
  VersionedSchema.declare_table Version.schema ~name:"event"
    Schema.
      [
        field
          ~constraints:[ primary_key ~auto_increment:true () ]
          "id" ~ty:Type.int;
        field
          (Wire.Event.Model.name Title)
          ~constraints:
            [
              not_null ();
              foreign_key ~table:Text.table ~columns:Expr.[ Text.id ] ();
            ]
          ~ty:Type.int;
        field "starts" ~constraints:[ not_null () ] ~ty:Type.text;
        field "ends" ~constraints:[ not_null () ] ~ty:Type.text;
        field
          (Wire.Event.Model.name Venue)
          ~constraints:[ not_null () ]
          ~ty:Type.text;
        field
          (Wire.Address.Model.name Line1)
          ~constraints:[ not_null () ]
          ~ty:Type.text;
        field (Wire.Address.Model.name Line2) ~ty:Type.text;
        field (Wire.Address.Model.name City) ~ty:Type.text;
        field (Wire.Address.Model.name Country) ~ty:Type.text;
        field
          (Wire.Address.Model.name PostCode)
          ~constraints:[ not_null () ]
          ~ty:Type.text;
        field
          (Wire.Event.Model.name Description)
          ~constraints:
            [ foreign_key ~table:Text.table ~columns:Expr.[ Text.id ] () ]
          ~ty:Type.int;
      ]
