open Petrol
open Petrol.Sqlite3
open Sql
module W = Wire.User.Model

let ( table,
      Expr.
        [
          id;
          household_id;
          admin;
          first_name;
          last_name;
          email;
          mobile;
          language;
          sign_in;
        ] ) =
  VersionedSchema.declare_table Version.schema ~name:"user"
    ~migrations:
      [
        ( VersionedSchema.version [ 1; 0; 2 ],
          [
            Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit)
              (Printf.sprintf
                 "ALTER TABLE user ADD COLUMN %s TEXT NOT NULL DEFAULT '%s'"
                 (W.name Language)
                 (Wire.Localised.language.encode Language.En_gb));
          ] );
        ( VersionedSchema.version [ 1; 0; 6 ],
          [
            Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit)
              (Printf.sprintf
                 "ALTER TABLE user ADD COLUMN sign_in TEXT NOT NULL DEFAULT \
                  '%s'"
                 (Wire.User.sign_in_codec.encode Link));
          ] );
      ]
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
        field (W.name Language) ~constraints:[ not_null () ] ~ty:Type.text;
        field "sign_in" ~constraints:[ not_null () ] ~ty:Type.text;
      ]
