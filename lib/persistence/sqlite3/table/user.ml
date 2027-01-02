open Petrol
open Petrol.Sqlite3
open Sql

let ( table,
      Expr.
        [
          id;
          household_id;
          admin;
          first_name;
          email;
          mobile;
          language;
          sign_in;
          last_name;
        ] ) =
  VersionedSchema.declare_table Version.schema ~name:"user"
    ~migrations:
      [
        ( VersionedSchema.version [ 1; 0; 2 ],
          [
            Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit)
              (Printf.sprintf
                 "ALTER TABLE user ADD COLUMN %s TEXT NOT NULL DEFAULT '%s'"
                 (Wire.User.Model.name Language)
                 (Wire.Localised.language_codec.encode Language.En_gb));
          ] );
        ( VersionedSchema.version [ 1; 0; 6 ],
          [
            Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit)
              (Printf.sprintf
                 "ALTER TABLE user ADD COLUMN sign_in TEXT NOT NULL DEFAULT \
                  '%s'"
                 (Wire.User.sign_in_codec.encode Link));
          ] );
        ( VersionedSchema.version [ 1; 0; 13 ],
          let last = Wire.User.Model.name LastName in
          let kept = "kept_" ^ last in
          List.map
            Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit)
            [
              Printf.sprintf "ALTER TABLE user ADD COLUMN %s TEXT" kept;
              Printf.sprintf "UPDATE user SET %s = %s" kept last;
              Printf.sprintf "ALTER TABLE user DROP COLUMN %s" last;
              Printf.sprintf "ALTER TABLE user RENAME COLUMN %s TO %s" kept last;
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
        field
          (Wire.User.Model.name FirstName)
          ~constraints:[ not_null () ]
          ~ty:Type.text;
        field (Wire.User.Model.name Email) ~ty:Type.text;
        field (Wire.User.Model.name Mobile) ~ty:Type.text;
        field
          (Wire.User.Model.name Language)
          ~constraints:[ not_null () ]
          ~ty:Type.text;
        field "sign_in" ~constraints:[ not_null () ] ~ty:Type.text;
        field (Wire.User.Model.name LastName) ~ty:Type.text;
      ]
