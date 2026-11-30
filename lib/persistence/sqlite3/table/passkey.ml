open Petrol
open Petrol.Sqlite3
open Sql

let table, Expr.[ id; user_id; credential_id; public_key; counter ] =
  VersionedSchema.declare_table Version.schema ~name:"passkey"
    ~since:(VersionedSchema.version [ 1; 0; 1 ])
    Schema.
      [
        field
          ~constraints:[ primary_key ~auto_increment:true () ]
          "id" ~ty:Type.int;
        field "user_id"
          ~constraints:[ not_null (); cascade User.table User.id ]
          ~ty:Type.int;
        field "credential_id"
          ~constraints:[ not_null (); unique () ]
          ~ty:Type.blob;
        field "public_key" ~constraints:[ not_null () ] ~ty:Type.blob;
        field "counter" ~constraints:[ not_null () ] ~ty:Type.int;
      ]
