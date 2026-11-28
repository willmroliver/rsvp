open Petrol
open Petrol.Sqlite3
open Sql
module D = Domain
module H = Wire.Household.Model
module L = Wire.Address.Model

let table, Expr.[ id; name; seats; line_1; line_2; city; country; post_code ] =
  VersionedSchema.declare_table Version.schema ~name:"household"
    Schema.
      [
        field
          ~constraints:[ primary_key ~auto_increment:true () ]
          "id" ~ty:Type.int;
        field (H.name Name) ~ty:Type.text;
        field (H.name Seats) ~constraints:[ not_null () ] ~ty:Type.int;
        field (L.name Line1) ~ty:Type.text;
        field (L.name Line2) ~ty:Type.text;
        field (L.name City) ~ty:Type.text;
        field (L.name Country) ~ty:Type.text;
        field (L.name PostCode) ~ty:Type.text;
      ]

let columns =
  [
    (H.name Name, Text name);
    (H.name Seats, Int seats);
    (L.name Line1, Text line_1);
    (L.name Line2, Text line_2);
    (L.name City, Text city);
    (L.name Country, Text country);
    (L.name PostCode, Text post_code);
  ]

let select () =
  Query.select
    Expr.
      [
        id;
        nullable name;
        seats;
        nullable line_1;
        nullable line_2;
        nullable city;
        nullable country;
        nullable post_code;
      ]
    ~from:table

let decode
    ( key,
      (name, (seats, (line_1, (line_2, (city, (country, (post_code, ()))))))) )
    =
  Wire.Household.decode
    [
      (H.name Name, opt name);
      (H.name Seats, string_of_int seats);
      (L.name Line1, opt line_1);
      (L.name Line2, opt line_2);
      (L.name City, opt city);
      (L.name Country, opt country);
      (L.name PostCode, opt post_code);
    ]
  |> Result.map (fun s -> (D.Household.Id key, s))

let by_id h = Expr.(id = i (D.Household.id_to_int h))
let get ~db h = select () |> Query.where (by_id h) |> find db decode
let all ~db = select () |> collect db decode
let page ~db args = page db table (select ()) decode args

let insert ~db settings =
  Query.insert ~table
    ~values:(assignments columns (Wire.Household.encode settings))
  |> Sql.insert db
  |> Lwt_result.map (fun i -> D.Household.Id i)

let update ~db h settings =
  Query.update ~table
    ~set:(assignments columns (Wire.Household.encode settings))
  |> Query.where (by_id h)
  |> exec db

let delete ~db h = Query.delete ~from:table |> Query.where (by_id h) |> exec db
