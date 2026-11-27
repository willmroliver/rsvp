open Domain.Location
open Petrol
open Petrol.Sqlite3
open Common

let table, Expr.[ id; line_1; line_2; city; country; post_code ] =
  VersionedSchema.declare_table Version.schema ~name:"address"
    Schema.
      [
        field
          ~constraints:[ primary_key ~auto_increment:true () ]
          "id" ~ty:Type.int;
        field "line_1" ~constraints:[ not_null () ] ~ty:Type.text;
        field "line_2" ~ty:Type.text;
        field "city" ~ty:Type.text;
        field "country" ~ty:Type.text;
        field "post_code" ~constraints:[ not_null () ] ~ty:Type.text;
      ]

let columns =
  [
    ("line_1", Text line_1);
    ("line_2", Text line_2);
    ("city", Text city);
    ("country", Text country);
    ("post_code", Text post_code);
  ]

let select () =
  Query.select
    Expr.
      [
        id; line_1; nullable line_2; nullable city; nullable country; post_code;
      ]
    ~from:table

let decode (key, (line_1, (line_2, (city, (country, (post_code, ())))))) =
  Wire.Strings.Location.decode
    [
      ("line_1", line_1);
      ("line_2", opt line_2);
      ("city", opt city);
      ("country", opt country);
      ("post_code", post_code);
    ]
  |> Result.map (fun a -> { a with id = Id key })

module Repo = Crud (struct
  type key = id
  type 'k t = 'k address

  let table = table
  let id = id
  let columns = columns
  let reader = Reader (select, decode)
  let encode = Wire.Strings.Location.Model.encode
  let key i = Id i
  let key_to_int = id_to_int
  let key_of r = r.id
end)
