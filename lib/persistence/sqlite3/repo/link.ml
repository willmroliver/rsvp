open Petrol
open Petrol.Sqlite3
open Sql
module T = Table.Link

let select () = Query.select Expr.[ T.id; T.household_id ] ~from:T.table

let decode (id, (household_id, ())) =
  Ok (Domain.Auth.Id.of_int id, Domain.Household.Id.of_int household_id)

let by_id l = Expr.(T.id = i (Domain.Auth.Id.to_int l))
let get ~db l = select () |> Query.where (by_id l) |> find db decode

let of_ids ~db ids =
  select ()
  |> Query.where (one_of T.id (List.map Domain.Auth.Id.to_int ids))
  |> collect db decode

let of_household ~db h =
  select ()
  |> Query.where Expr.(T.household_id = i (Domain.Household.Id.to_int h))
  |> collect db decode

let insert ~db h =
  Query.insert ~table:T.table
    ~values:[ Expr.(T.household_id := i (Domain.Household.Id.to_int h)) ]
  |> Sql.insert db
  |> Lwt_result.map Domain.Auth.Id.of_int

let delete ~db l =
  Query.delete ~from:T.table |> Query.where (by_id l) |> exec db
