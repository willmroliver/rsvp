open Petrol
open Petrol.Sqlite3
open Sql
module D = Domain
module W = Wire.Form.Model

let table, Expr.[ id; named; event_id; title ] =
  VersionedSchema.declare_table Version.schema ~name:"form"
    Schema.
      [
        field
          ~constraints:[ primary_key ~auto_increment:true () ]
          "id" ~ty:Type.int;
        field "builtin" ~constraints:[ unique () ] ~ty:Type.text;
        field "event_id"
          ~constraints:[ cascade Event.table Event.id ]
          ~ty:Type.int;
        field (W.name Title) ~constraints:[ not_null () ] ~ty:Type.text;
      ]

let select () =
  Query.select Expr.[ id; nullable named; nullable event_id; title ] ~from:table

let decode (key, (builtin, (event, (title, ())))) =
  let owner =
    Option.fold ~none:D.Form.Profile
      ~some:(fun e -> D.Form.Event (D.Event.Id e))
      event
  in
  Wire.Form.decode ~owner [ (W.name Title, title) ]
  |> Result.map (fun (f : _ D.Form.form) ->
      { f with id = D.Form.Id key; builtin })

let by_id form = Expr.(id = i (D.Form.id_to_int form))
let profile_owned = Expr.is_null event_id
let event_owned = Expr.is_not_null event_id
let owned_by events = Expr.(in_ event_id events)

let not_owned_by events =
  Expr.(is_not_null event_id && not (in_ event_id events))

let ids where = Query.select Expr.[ id ] ~from:table |> Query.where where
let where ~db w = select () |> Query.where w |> collect db decode
let get ~db form = select () |> Query.where (by_id form) |> find db decode
let all ~db = select () |> collect db decode
let of_event ~db e = where ~db Expr.(event_id = i (D.Event.id_to_int e))

let builtin ~db name =
  where ~db Expr.(named = s name) |> Lwt_result.map (fun l -> List.nth_opt l 0)

let insert ~db (form : D.Form.draft D.Form.form) =
  let owner =
    match form.owner with
    | Event e -> [ Expr.(event_id := i (D.Event.id_to_int e)) ]
    | Profile -> []
  in
  let name =
    Option.fold ~none:[] ~some:(fun n -> [ Expr.(named := s n) ]) form.builtin
  in
  Query.insert ~table
    ~values:((Expr.(title := s (D.Text.to_string form.title)) :: owner) @ name)
  |> Sql.insert db
  |> Lwt_result.map (fun i -> D.Form.Id i)

let rename ~db form t =
  Query.update ~table ~set:Expr.[ title := s (D.Text.to_string t) ]
  |> Query.where (by_id form)
  |> exec db

let delete ~db form =
  Query.delete ~from:table |> Query.where (by_id form) |> exec db
