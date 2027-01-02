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
  |> Result.map (fun settings -> (Domain.Household.Id.of_int key, settings))

let values (settings : Domain.Household.settings) =
  let line field =
    Option.map Domain.Text.to_string (Option.bind settings.address field)
  in
  [
    maybe name (Option.map Domain.Text.to_string settings.name);
    maybe line_1 (line (fun (a : Domain.Address.complete) -> Some a.line_1));
    maybe line_2 (line (fun a -> a.line_2));
    maybe city (line (fun a -> a.city));
    maybe country (line (fun a -> a.country));
    maybe post_code (line (fun a -> Some a.post_code));
  ]

let by_id h = Expr.(id = i (Domain.Household.Id.to_int h))
let get ~db h = select () |> Query.where (by_id h) |> find db decode
let list ~db = select () |> collect db decode

let of_ids ~db ids =
  select ()
  |> Query.where (one_of id (List.map Domain.Household.Id.to_int ids))
  |> collect db decode

let of_users ~db users =
  select ()
  |> Query.where
       (Expr.in_ id
          (Query.select [ Table.User.household_id ] ~from:Table.User.table
          |> Query.where
               (one_of Table.User.id (List.map Domain.User.Id.to_int users))))
  |> collect db decode

let holding members =
  Expr.in_ id
    (Query.select [ Table.User.household_id ] ~from:Table.User.table
    |> Query.where (Expr.in_ Table.User.id members))

let invited e =
  holding
    (Query.select [ Table.Event_user.user_id ] ~from:Table.Event_user.table
    |> Query.where
         Expr.(Table.Event_user.event_id = i (Domain.Event.Id.to_int e)))

let shown = function
  | Domain.Household.Everyone -> Expr.true_
  | Tagged t ->
      holding
        (Query.select [ Table.User_tag.user_id ] ~from:Table.User_tag.table
        |> Query.where Expr.(Table.User_tag.tag_id = i (Domain.Tag.Id.to_int t))
        )
  | Invited e -> invited e
  | Uninvited e -> Expr.not (invited e)

let page ~db selection args =
  Sql.page db table ~where:(shown selection) (select ()) decode args

let insert ~db settings =
  Query.insert ~table ~values:(values settings)
  |> Sql.insert db
  |> Lwt_result.map Domain.Household.Id.of_int

let update ~db h settings =
  Query.update ~table ~set:(values settings) |> Query.where (by_id h) |> exec db

let delete ~db h = Query.delete ~from:table |> Query.where (by_id h) |> exec db
