open Petrol
open Petrol.Sqlite3
open Sql

let table, Expr.[ album_id; event_id ] =
  VersionedSchema.declare_table Version.schema ~name:"album_event"
    ~since:(VersionedSchema.version [ 1; 0; 9 ])
    ~constraints:[ Schema.table_primary_key [ "album_id"; "event_id" ] ]
    Schema.
      [
        field "album_id"
          ~constraints:[ not_null (); cascade Album.table Album.id ]
          ~ty:Type.int;
        field "event_id"
          ~constraints:
            [
              not_null ();
              foreign_key ~table:Event.table ~columns:Expr.[ Event.id ] ();
            ]
          ~ty:Type.int;
      ]
