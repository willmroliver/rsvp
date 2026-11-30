open Petrol
open Petrol.Sqlite3
open Sql
open Table.Link
module D = Domain

type db = Caqti_lwt.connection

let select () = Query.select Expr.[ id; household_id ] ~from:table
let decode (l, (h, ())) = Ok (D.Auth.Id l, D.Household.Id h)
let by_id l = Expr.(id = i (D.Auth.id_to_int l))
let get ~db l = select () |> Query.where (by_id l) |> find db decode
let list ~db = select () |> collect db decode

let within ~db ids =
  select ()
  |> Query.where (one_of id (List.map D.Auth.id_to_int ids))
  |> collect db decode

let of_household ~db h =
  select ()
  |> Query.where Expr.(household_id = i (D.Household.id_to_int h))
  |> collect db decode

let insert ~db h =
  Query.insert ~table
    ~values:[ Expr.(household_id := i (D.Household.id_to_int h)) ]
  |> Sql.insert db
  |> Lwt_result.map (fun i -> D.Auth.Id i)

let delete ~db l = Query.delete ~from:table |> Query.where (by_id l) |> exec db
