open Petrol
open Petrol.Sqlite3
open Sql

let table, Expr.[ album_id; photo_id ] =
  VersionedSchema.declare_table Version.schema ~name:"album_photo"
    ~since:(VersionedSchema.version [ 1; 0; 9 ])
    ~constraints:
      [
        Schema.table_primary_key ~on_conflict:`IGNORE [ "album_id"; "photo_id" ];
      ]
    Schema.
      [
        field "album_id"
          ~constraints:[ not_null (); cascade Album.table Album.id ]
          ~ty:Type.int;
        field "photo_id"
          ~constraints:[ not_null (); cascade Photo.table Photo.id ]
          ~ty:Type.int;
      ]
