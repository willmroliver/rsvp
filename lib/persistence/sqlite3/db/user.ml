open Domain.User
open Petrol
open Petrol.Sqlite3
open Common

let table, Expr.[ id; first_name; last_name; email; mobile; address_id ] =
  VersionedSchema.declare_table Version.schema ~name:"user"
    Schema.
      [
        field
          ~constraints:[ primary_key ~auto_increment:true () ]
          "id" ~ty:Type.int;
        field "first_name" ~constraints:[ not_null () ] ~ty:Type.text;
        field "last_name" ~constraints:[ not_null () ] ~ty:Type.text;
        field "email" ~ty:Type.text;
        field "mobile" ~ty:Type.text;
        field "address_id"
          ~constraints:
            [
              foreign_key ~table:Address.table ~columns:[ Address.id ]
                ~on_update:`CASCADE ~on_delete:`SET_NULL ();
            ]
          ~ty:Type.int;
      ]

let columns =
  [
    ("first_name", Text first_name);
    ("last_name", Text last_name);
    ("email", Text email);
    ("mobile", Text mobile);
    ("address_id", Int address_id);
  ]

let select () =
  Query.select
    Expr.
      [
        id;
        first_name;
        last_name;
        nullable email;
        nullable mobile;
        nullable address_id;
      ]
    ~from:table

let decode (key, (first_name, (last_name, (email, (mobile, (address_id, ()))))))
    =
  Wire.Strings.User.decode
    [
      ("first_name", first_name);
      ("last_name", last_name);
      ("email", opt email);
      ("mobile", opt mobile);
      ("address_id", opt_int address_id);
    ]
  |> Result.map (fun u -> { u with id = Id key })

module Repo = Crud (struct
  type key = id
  type 'k t = 'k user

  let table = table
  let id = id
  let columns = columns
  let reader = Reader (select, decode)
  let encode = Wire.Strings.User.Model.encode
  let key i = Id i
  let key_to_int = id_to_int
  let key_of r = r.id
end)
