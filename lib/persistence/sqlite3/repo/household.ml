open Petrol
open Petrol.Sqlite3
open Sql
module T = Table.Household

let select () =
  Query.select
    Expr.
      [
        T.id;
        nullable T.name;
        nullable T.line_1;
        nullable T.line_2;
        nullable T.city;
        nullable T.country;
        nullable T.post_code;
      ]
    ~from:T.table

let decode (id, (name, (line_1, (line_2, (city, (country, (post_code, ())))))))
    =
  Wire.Household.decode
    [
      (Wire.Household.Model.name Name, opt name);
      (Wire.Address.Model.name Line1, opt line_1);
      (Wire.Address.Model.name Line2, opt line_2);
      (Wire.Address.Model.name City, opt city);
      (Wire.Address.Model.name Country, opt country);
      (Wire.Address.Model.name PostCode, opt post_code);
    ]
  |> Result.map (fun settings -> (Domain.Household.Id.of_int id, settings))

let values (settings : Domain.Household.settings) =
  let line field =
    Option.map Domain.Text.to_string (Option.bind settings.address field)
  in
  [
    maybe T.name (Option.map Domain.Text.to_string settings.name);
    maybe T.line_1 (line (fun (a : Domain.Address.complete) -> Some a.line_1));
    maybe T.line_2 (line (fun a -> a.line_2));
    maybe T.city (line (fun a -> a.city));
    maybe T.country (line (fun a -> a.country));
    maybe T.post_code (line (fun a -> Some a.post_code));
  ]

let by_id h = Expr.(T.id = i (Domain.Household.Id.to_int h))
let get ~db h = select () |> Query.where (by_id h) |> find db decode
let all ~db = select () |> collect db decode

let of_ids ~db ids =
  select ()
  |> Query.where (one_of T.id (List.map Domain.Household.Id.to_int ids))
  |> collect db decode

let of_users ~db users =
  select ()
  |> Query.where
       (Expr.in_ T.id
          (Query.select [ Table.User.household_id ] ~from:Table.User.table
          |> Query.where
               (one_of Table.User.id (List.map Domain.User.Id.to_int users))))
  |> collect db decode

let holding members =
  Expr.in_ T.id
    (Query.select [ Table.User.household_id ] ~from:Table.User.table
    |> Query.where (Expr.in_ Table.User.id members))

let invited e =
  holding
    (Query.select [ Table.Event_user.user_id ] ~from:Table.Event_user.table
    |> Query.where
         Expr.(Table.Event_user.event_id = i (Domain.Event.Id.to_int e)))

let tagged t =
  holding
    (Query.select [ Table.User_tag.user_id ] ~from:Table.User_tag.table
    |> Query.where Expr.(Table.User_tag.tag_id = i (Domain.Tag.Id.to_int t)))

let any matches = function
  | [] -> Expr.true_
  | values ->
      List.fold_left (fun e v -> Expr.(e || matches v)) Expr.false_ values

let shown (selection : Domain.Household.selection) =
  Expr.(
    any tagged selection.tagged
    && any invited selection.invited
    && any (fun e -> not (invited e)) selection.uninvited)

let list ~db selection args =
  Sql.page db T.table ~where:(shown selection) (select ()) decode args

let insert ~db settings =
  Query.insert ~table:T.table ~values:(values settings)
  |> Sql.insert db
  |> Lwt_result.map Domain.Household.Id.of_int

let update ~db h settings =
  Query.update ~table:T.table ~set:(values settings)
  |> Query.where (by_id h)
  |> exec db

let delete ~db h =
  Query.delete ~from:T.table |> Query.where (by_id h) |> exec db
