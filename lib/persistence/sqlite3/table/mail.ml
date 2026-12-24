open Petrol
open Petrol.Sqlite3

let table, Expr.[ id; subject; content ] =
  VersionedSchema.declare_table Version.schema ~name:"mail"
    ~since:(VersionedSchema.version [ 1; 0; 4 ])
    Schema.
      [
        field
          ~constraints:[ primary_key ~auto_increment:true () ]
          "id" ~ty:Type.int;
        field
          (Wire.Mail.Model.name Subject)
          ~constraints:
            [
              not_null ();
              foreign_key ~table:Text.table ~columns:Expr.[ Text.id ] ();
            ]
          ~ty:Type.int;
        field
          (Wire.Mail.Model.name Content)
          ~constraints:[ not_null () ]
          ~ty:Type.text;
      ]
