open Petrol
open Petrol.Sqlite3
open Sql
open Table.Form
module D = Domain

type db = Caqti_lwt.connection

let select () = Query.select Expr.[ title; id; nullable named ] ~from:table

let decode texts (heading, (key, (builtin, ()))) =
  Result.map
    (fun title ->
      ({ id = D.Form.Id key; builtin; title; questions = [] } : _ D.Form.t))
    (Texts.find texts heading)

let by_id form = Expr.(id = i (D.Form.id_to_int form))
let event_in events = one_of event_id (List.map D.Event.id_to_int events)
let get ~db form = select () |> Query.where (by_id form) |> find db Result.ok
let list ~db = select () |> collect db Result.ok

let profile ~db =
  select () |> Query.where (Expr.is_not_null named) |> collect db Result.ok

let builtin ~db name =
  select () |> Query.where Expr.(named = s name) |> collect db Result.ok

let of_events ~db events =
  Query.select Expr.[ event_id; title; id; nullable named ] ~from:table
  |> Query.where (event_in events)
  |> collect db Result.ok

let ids_of_events events =
  Query.select Expr.[ id ] ~from:table |> Query.where (event_in events)

let ids_of_other_events events =
  Query.select Expr.[ id ] ~from:table
  |> Query.where Expr.(is_not_null event_id && not (event_in events))

let ids_of_profile () =
  Query.select Expr.[ id ] ~from:table |> Query.where (Expr.is_not_null named)

let insert ~db event (form : D.Form.draft D.Form.t) heading =
  Query.insert ~table
    ~values:
      (Expr.(title := i (D.Localised.id_to_int heading))
      :: maybe named form.builtin
      :: Option.to_list
           (Option.map
              (fun e -> Expr.(event_id := i (D.Event.id_to_int e)))
              event))
  |> Sql.insert db
  |> Lwt_result.map (fun i -> D.Form.Id i)

let delete ~db form =
  Query.delete ~from:table |> Query.where (by_id form) |> exec db
