open Petrol
open Petrol.Sqlite3
open Sql

let table, Expr.[ link_id; user_id ] =
  VersionedSchema.declare_table Version.schema ~name:"auth_link_user"
    Schema.
      [
        field "link_id"
          ~constraints:[ not_null (); cascade Link.table Link.id ]
          ~ty:Type.int;
        field "user_id"
          ~constraints:[ not_null (); unique (); cascade User.table User.id ]
          ~ty:Type.int;
      ]
