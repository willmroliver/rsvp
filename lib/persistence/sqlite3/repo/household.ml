open Petrol
open Petrol.Sqlite3
open Sql
open Table.Household

let select () =
  Query.select
    Expr.
      [
        id;
        nullable name;
        nullable line_1;
        nullable line_2;
        nullable city;
        nullable country;
        nullable post_code;
      ]
    ~from:table

let decode (key, (named, (first, (second, (town, (nation, (code, ()))))))) =
  Wire.Household.decode
    [
      (Wire.Household.Model.name Name, opt named);
      (Wire.Address.Model.name Line1, opt first);
      (Wire.Address.Model.name Line2, opt second);
      (Wire.Address.Model.name City, opt town);
      (Wire.Address.Model.name Country, opt nation);
      (Wire.Address.Model.name PostCode, opt code);
    ]
  |> Result.map (fun settings -> (Domain.Household.Id key, settings))

let values (settings : Domain.Household.settings) =
  let line field =
    Option.bind settings.address (fun a ->
        Option.map Domain.Text.to_string (field a))
  in
  [
    maybe name (Option.map Domain.Text.to_string settings.name);
    maybe line_1 (line (fun (a : _ Domain.Address.t) -> a.line_1));
    maybe line_2 (line (fun a -> a.line_2));
    maybe city (line (fun a -> a.city));
    maybe country (line (fun a -> a.country));
    maybe post_code (line (fun a -> a.post_code));
  ]

let by_id h = Expr.(id = i (Domain.Household.id_to_int h))
let get ~db h = select () |> Query.where (by_id h) |> find db decode
let list ~db = select () |> collect db decode
let page ~db args = Sql.page db table (select ()) decode args

let insert ~db settings =
  Query.insert ~table ~values:(values settings)
  |> Sql.insert db
  |> Lwt_result.map (fun i -> Domain.Household.Id i)

let update ~db h settings =
  Query.update ~table ~set:(values settings) |> Query.where (by_id h) |> exec db

let delete ~db h = Query.delete ~from:table |> Query.where (by_id h) |> exec db
