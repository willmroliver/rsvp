open Petrol
open Petrol.Sqlite3
open Sql
module W = Wire.Photo.Model

let ( table,
      Expr.[ id; digest; uploader_id; format; width; height; taken; caption ] )
    =
  VersionedSchema.declare_table Version.schema ~name:"photo"
    ~since:(VersionedSchema.version [ 1; 0; 8 ])
    Schema.
      [
        field
          ~constraints:[ primary_key ~auto_increment:true () ]
          "id" ~ty:Type.int;
        field "digest" ~constraints:[ not_null (); unique () ] ~ty:Type.text;
        field "uploader_id"
          ~constraints:
            [
              foreign_key ~table:User.table
                ~columns:Expr.[ User.id ]
                ~on_update:`CASCADE ~on_delete:`SET_NULL ();
            ]
          ~ty:Type.int;
        field "format" ~constraints:[ not_null () ] ~ty:Type.text;
        field "width" ~constraints:[ not_null () ] ~ty:Type.int;
        field "height" ~constraints:[ not_null () ] ~ty:Type.int;
        field "taken" ~ty:Type.text;
        field (W.name Caption) ~ty:Type.text;
      ]
