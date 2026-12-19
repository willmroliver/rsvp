open Petrol
open Petrol.Sqlite3
open Sql

let table, Expr.[ mail_id; user_id; sent ] =
  VersionedSchema.declare_table Version.schema ~name:"mail_user"
    ~since:(VersionedSchema.version [ 1; 0; 5 ])
    Schema.
      [
        field "mail_id"
          ~constraints:[ not_null (); cascade Mail.table Mail.id ]
          ~ty:Type.int;
        field "user_id"
          ~constraints:[ not_null (); cascade User.table User.id ]
          ~ty:Type.int;
        field "sent" ~constraints:[ not_null () ] ~ty:Type.text;
      ]
