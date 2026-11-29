open Petrol
open Petrol.Sqlite3
open Sql
open Table.Household
module D = Domain
module H = Wire.Household.Model
module L = Wire.Address.Model

type db = Caqti_lwt.connection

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
    (key, (named, (size, (first, (second, (town, (nation, (code, ())))))))) =
  Wire.Household.decode
    [
      (H.name Name, opt named);
      (H.name Seats, string_of_int size);
      (L.name Line1, opt first);
      (L.name Line2, opt second);
      (L.name City, opt town);
      (L.name Country, opt nation);
      (L.name PostCode, opt code);
    ]
  |> Result.map (fun settings -> (D.Household.Id key, settings))

let values (settings : D.Household.settings) =
  let line field =
    Option.bind settings.address (fun a ->
        Option.map D.Text.to_string (field a))
  in
  [
    maybe name (Option.map D.Text.to_string settings.name);
    Expr.(seats := i (D.Household.Seats.to_int settings.seats));
    maybe line_1 (line (fun (a : _ D.Address.t) -> a.line_1));
    maybe line_2 (line (fun a -> a.line_2));
    maybe city (line (fun a -> a.city));
    maybe country (line (fun a -> a.country));
    maybe post_code (line (fun a -> a.post_code));
  ]

let by_id h = Expr.(id = i (D.Household.id_to_int h))
let get ~db h = select () |> Query.where (by_id h) |> find db decode
let list ~db = select () |> collect db decode
let page ~db args = Sql.page db table (select ()) decode args

let insert ~db settings =
  Query.insert ~table ~values:(values settings)
  |> Sql.insert db
  |> Lwt_result.map (fun i -> D.Household.Id i)

let update ~db h settings =
  Query.update ~table ~set:(values settings) |> Query.where (by_id h) |> exec db

let delete ~db h = Query.delete ~from:table |> Query.where (by_id h) |> exec db
