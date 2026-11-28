open Petrol
open Petrol.Sqlite3
open Sql
module D = Domain

let table, Expr.[ id; household_id ] =
  VersionedSchema.declare_table Version.schema ~name:"auth_link"
    Schema.
      [
        field
          ~constraints:[ primary_key ~auto_increment:true () ]
          "id" ~ty:Type.int;
        field "household_id"
          ~constraints:[ not_null (); cascade Household.table Household.id ]
          ~ty:Type.int;
      ]

let select () = Query.select Expr.[ id; household_id ] ~from:table
let decode (l, (h, ())) = Ok (D.Auth.Id l, D.Household.Id h)
let by_id l = Expr.(id = i (D.Auth.id_to_int l))
let get ~db l = select () |> Query.where (by_id l) |> find db decode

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
