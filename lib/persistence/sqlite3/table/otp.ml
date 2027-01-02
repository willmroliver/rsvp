open Petrol
open Petrol.Sqlite3
open Sql

let table, Expr.[ id; user_id; digest; expires; tries ] =
  VersionedSchema.declare_table Version.schema ~name:"otp"
    ~since:(VersionedSchema.version [ 1; 0; 6 ])
    ~migrations:
      [
        ( VersionedSchema.version [ 1; 0; 16 ],
          [
            Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit)
              "ALTER TABLE code RENAME TO otp";
          ] );
      ]
    Schema.
      [
        field
          ~constraints:[ primary_key ~auto_increment:true () ]
          "id" ~ty:Type.int;
        field "user_id"
          ~constraints:[ not_null (); cascade User.table User.id ]
          ~ty:Type.int;
        field "digest" ~constraints:[ not_null () ] ~ty:Type.text;
        field "expires" ~constraints:[ not_null () ] ~ty:Type.int;
        field "tries" ~constraints:[ not_null () ] ~ty:Type.int;
      ]
