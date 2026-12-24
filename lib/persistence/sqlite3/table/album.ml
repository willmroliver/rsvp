open Petrol
open Petrol.Sqlite3
open Sql

let table, Expr.[ id; title; description; access ] =
  VersionedSchema.declare_table Version.schema ~name:"album"
    ~since:(VersionedSchema.version [ 1; 0; 9 ])
    Schema.
      [
        field
          ~constraints:[ primary_key ~auto_increment:true () ]
          "id" ~ty:Type.int;
        field
          (Wire.Photo.Album.Model.name Title)
          ~constraints:
            [
              not_null ();
              foreign_key ~table:Text.table ~columns:Expr.[ Text.id ] ();
            ]
          ~ty:Type.int;
        field
          (Wire.Photo.Album.Model.name Description)
          ~constraints:
            [ foreign_key ~table:Text.table ~columns:Expr.[ Text.id ] () ]
          ~ty:Type.int;
        field
          (Wire.Photo.Album.Model.name Access)
          ~constraints:[ not_null () ]
          ~ty:Type.text;
      ]
