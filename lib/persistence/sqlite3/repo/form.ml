open Petrol
open Petrol.Sqlite3
open Sql
open Table.Form
module D = Domain
module W = Wire.Form.Model

type db = Caqti_lwt.connection

let select () = Query.select Expr.[ id; nullable named; title ] ~from:table

let decode (key, (builtin, (heading, ()))) =
  Wire.Form.decode [ (W.name Title, heading) ]
  |> Result.map (fun (f : _ D.Form.t) -> { f with id = D.Form.Id key; builtin })

let by_id form = Expr.(id = i (D.Form.id_to_int form))
let event_in events = one_of event_id (List.map D.Event.id_to_int events)
let get ~db form = select () |> Query.where (by_id form) |> find db decode
let list ~db = select () |> collect db decode

let profile ~db =
  select () |> Query.where (Expr.is_null event_id) |> collect db decode

let builtin ~db name =
  select ()
  |> Query.where Expr.(named = s name)
  |> collect db decode
  |> Lwt_result.map (fun forms -> List.nth_opt forms 0)

let of_events ~db events =
  Query.select Expr.[ event_id; id; nullable named; title ] ~from:table
  |> Query.where (event_in events)
  |> collect db (fun (e, row) ->
      Result.map (fun f -> (D.Event.Id e, f)) (decode row))

let ids_of_events events =
  Query.select Expr.[ id ] ~from:table |> Query.where (event_in events)

let ids_of_other_events events =
  Query.select Expr.[ id ] ~from:table
  |> Query.where Expr.(is_not_null event_id && not (event_in events))

let ids_of_profile () =
  Query.select Expr.[ id ] ~from:table |> Query.where (Expr.is_null event_id)

let insert ~db event (form : D.Form.draft D.Form.t) =
  Query.insert ~table
    ~values:
      (Expr.(title := s (D.Text.to_string form.title))
      :: maybe named form.builtin
      :: Option.to_list
           (Option.map
              (fun e -> Expr.(event_id := i (D.Event.id_to_int e)))
              event))
  |> Sql.insert db
  |> Lwt_result.map (fun i -> D.Form.Id i)

let rename ~db form name =
  Query.update ~table ~set:Expr.[ title := s (D.Text.to_string name) ]
  |> Query.where (by_id form)
  |> exec db

let delete ~db form =
  Query.delete ~from:table |> Query.where (by_id form) |> exec db
