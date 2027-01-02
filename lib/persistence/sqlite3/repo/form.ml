open Petrol
open Petrol.Sqlite3
open Sql
module T = Table.Form

let select () =
  Query.select
    Expr.[ T.title; T.id; nullable T.named; nullable T.event_id ]
    ~from:T.table

let place builtin event =
  match (builtin, event) with
  | Some name, None -> Ok (Domain.Form.Builtin name)
  | None, Some e -> Ok (Domain.Form.Event (Domain.Event.Id.of_int e))
  | None, None -> Ok Domain.Form.Alone
  | Some _, Some _ ->
      Error
        (Encoding.Error.one "event_id" (Invalid "a built-in form has no event"))

let decode texts (title, (id, (named, (event_id, ())))) =
  let open Encoding.Decode in
  let+ title = Texts.decode texts title and+ place = place named event_id in
  ({ id = Domain.Form.Id.of_int id; place; title; questions = [] }
    : _ Domain.Form.t)

let by_id form = Expr.(T.id = i (Domain.Form.Id.to_int form))
let event_in events = one_of T.event_id (List.map Domain.Event.Id.to_int events)
let get ~db form = select () |> Query.where (by_id form) |> find db Result.ok
let list ~db = select () |> collect db Result.ok

let of_ids ~db ids =
  select ()
  |> Query.where (one_of T.id (List.map Domain.Form.Id.to_int ids))
  |> collect db Result.ok

let with_photos ~db =
  select ()
  |> Query.where
       Expr.(
         in_ T.id
           (Query.select [ Table.Question.form_id ] ~from:Table.Question.table
           |> Query.where
                (Table.Question.kind
                = s Wire.Form.Question.Kind.(codec.encode Photos))))
  |> collect db Result.ok

let profile ~db =
  select () |> Query.where (Expr.is_not_null T.named) |> collect db Result.ok

let builtin ~db name =
  select () |> Query.where Expr.(T.named = s name) |> collect db Result.ok

let of_events ~db events =
  select () |> Query.where (event_in events) |> collect db Result.ok

let ids_of_events events =
  Query.select Expr.[ T.id ] ~from:T.table |> Query.where (event_in events)

let ids_of_other_events events =
  Query.select Expr.[ T.id ] ~from:T.table
  |> Query.where Expr.(is_not_null T.event_id && not (event_in events))

let ids_asking user =
  Query.select Expr.[ T.id ] ~from:T.table
  |> Query.where
       Expr.(
         is_null T.event_id
         || in_ T.event_id
              (Query.select
                 [ Table.Event_user.event_id ]
                 ~from:Table.Event_user.table
              |> Query.where
                   (Table.Event_user.user_id = user
                   && Table.Event_user.response
                      = s (Wire.Event.response_codec.encode Accepted))))

let asking ~db u =
  ids_asking (Expr.i (Domain.User.Id.to_int u))
  |> collect db (fun (f, ()) -> Ok (Domain.Form.Id.of_int f))

let ids_of_profile () =
  Query.select Expr.[ T.id ] ~from:T.table
  |> Query.where (Expr.is_not_null T.named)

let insert ~db (form : Domain.Form.(draft t)) heading =
  Query.insert ~table:T.table
    ~values:
      (Expr.(T.title := i (Domain.Localised.Id.to_int heading))
      ::
      (match form.place with
      | Builtin name -> [ Expr.(T.named := s name) ]
      | Event e -> [ Expr.(T.event_id := i (Domain.Event.Id.to_int e)) ]
      | Alone -> []))
  |> Sql.insert db
  |> Lwt_result.map Domain.Form.Id.of_int

let delete ~db form =
  Query.delete ~from:T.table |> Query.where (by_id form) |> exec db
