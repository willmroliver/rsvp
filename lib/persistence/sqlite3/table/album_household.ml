open Petrol
open Petrol.Sqlite3
open Sql

let table, Expr.[ album_id; household_id ] =
  VersionedSchema.declare_table Version.schema ~name:"album_household"
    ~since:(VersionedSchema.version [ 1; 0; 9 ])
    ~constraints:[ Schema.table_primary_key [ "album_id"; "household_id" ] ]
    Schema.
      [
        field "album_id"
          ~constraints:[ not_null (); cascade Album.table Album.id ]
          ~ty:Type.int;
        field "household_id"
          ~constraints:
            [
              not_null ();
              foreign_key ~table:Household.table
                ~columns:Expr.[ Household.id ]
                ();
            ]
          ~ty:Type.int;
      ]
