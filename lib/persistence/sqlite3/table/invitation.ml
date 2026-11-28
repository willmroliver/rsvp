open Petrol
open Petrol.Sqlite3
open Sql
module D = Domain

let table, Expr.[ household_id; event_id ] =
  VersionedSchema.declare_table Version.schema ~name:"invitation"
    ~constraints:[ Schema.table_primary_key [ "household_id"; "event_id" ] ]
    Schema.
      [
        field "household_id"
          ~constraints:[ not_null (); cascade Household.table Household.id ]
          ~ty:Type.int;
        field "event_id"
          ~constraints:[ not_null (); cascade Event.table Event.id ]
          ~ty:Type.int;
      ]

let of_household h = Expr.(household_id = i (D.Household.id_to_int h))

let event_ids h =
  Query.select Expr.[ event_id ] ~from:table |> Query.where (of_household h)

let events ~db h = event_ids h |> collect db (fun (e, ()) -> Ok (D.Event.Id e))

let replace ~db h events =
  let* () =
    Query.delete ~from:table |> Query.where (of_household h) |> exec db
  in
  each
    (fun e ->
      Query.insert ~table
        ~values:
          Expr.
            [
              household_id := i (D.Household.id_to_int h);
              event_id := i (D.Event.id_to_int e);
            ]
      |> exec db)
    events
