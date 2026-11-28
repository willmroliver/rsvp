open Petrol
open Petrol.Sqlite3
open Sql
module D = Domain
module W = Wire.User.Model

let ( table,
      Expr.[ id; household_id; admin; first_name; last_name; email; mobile ] ) =
  VersionedSchema.declare_table Version.schema ~name:"user"
    Schema.
      [
        field
          ~constraints:[ primary_key ~auto_increment:true () ]
          "id" ~ty:Type.int;
        field "household_id"
          ~constraints:[ not_null (); cascade Household.table Household.id ]
          ~ty:Type.int;
        field "admin" ~constraints:[ not_null () ] ~ty:Type.bool;
        field (W.name FirstName) ~constraints:[ not_null () ] ~ty:Type.text;
        field (W.name LastName) ~constraints:[ not_null () ] ~ty:Type.text;
        field (W.name Email) ~ty:Type.text;
        field (W.name Mobile) ~ty:Type.text;
      ]

let columns =
  [
    (W.name FirstName, Text first_name);
    (W.name LastName, Text last_name);
    (W.name Email, Text email);
    (W.name Mobile, Text mobile);
  ]

let select () =
  Query.select
    Expr.[ id; admin; first_name; last_name; nullable email; nullable mobile ]
    ~from:table

let decode (key, (admin, (first_name, (last_name, (email, (mobile, ())))))) =
  Wire.User.decode
    [
      (W.name FirstName, first_name);
      (W.name LastName, last_name);
      (W.name Email, opt email);
      (W.name Mobile, opt mobile);
    ]
  |> Result.map (fun (u : _ D.User.user) ->
      { u with id = D.User.Id key; admin })

let in_household h = Expr.(household_id = i (D.Household.id_to_int h))

let of_household_ids h =
  Query.select Expr.[ id ] ~from:table |> Query.where (in_household h)

include Crud (struct
  type key = D.User.id
  type 'k t = 'k D.User.user

  let table = table
  let id = id
  let columns = columns
  let reader = Reader (select, decode)
  let encode = Wire.User.encode
  let key i = D.User.Id i
  let key_to_int = D.User.id_to_int
  let key_of (r : _ D.User.user) = r.id
end)

let of_household ~db h =
  select () |> Query.where (in_household h) |> collect db decode

let household ~db u =
  Query.select Expr.[ household_id ] ~from:table
  |> Query.where Expr.(id = i (D.User.id_to_int u))
  |> find db (fun (h, ()) -> Ok (D.Household.Id h))

let insert ~db h user =
  Query.insert ~table
    ~values:
      (Expr.(household_id := i (D.Household.id_to_int h))
      :: Expr.(admin := false_)
      :: assignments columns (Wire.User.encode user))
  |> Sql.insert db
  |> Lwt_result.map (fun i -> D.User.Id i)

let promote ~db u =
  Query.update ~table ~set:Expr.[ admin := true_ ]
  |> Query.where Expr.(id = i (D.User.id_to_int u))
  |> exec db
