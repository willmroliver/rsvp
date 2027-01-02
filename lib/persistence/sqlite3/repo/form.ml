open Petrol
open Petrol.Sqlite3
open Sql
open Table.Form

let select () =
  Query.select Expr.[ title; id; nullable named; nullable event_id ] ~from:table

let place builtin event =
  match (builtin, event) with
  | Some name, None -> Ok (Domain.Form.Builtin name)
  | None, Some e -> Ok (Domain.Form.Event (Domain.Event.Id.of_int e))
  | None, None -> Ok Domain.Form.Alone
  | Some _, Some _ ->
      Error
        (Encoding.Error.one "event_id" (Invalid "a built-in form has no event"))

let decode texts (heading, (key, (builtin, (event, ())))) =
  let open Encoding.Decode in
  let+ title = Texts.decode texts heading and+ place = place builtin event in
  ({ id = Domain.Form.Id.of_int key; place; title; questions = [] }
    : _ Domain.Form.t)

let by_id form = Expr.(id = i (Domain.Form.Id.to_int form))
let event_in events = one_of event_id (List.map Domain.Event.Id.to_int events)
let get ~db form = select () |> Query.where (by_id form) |> find db Result.ok
let list ~db = select () |> collect db Result.ok

let of_ids ~db ids =
  select ()
  |> Query.where (one_of id (List.map Domain.Form.Id.to_int ids))
  |> collect db Result.ok

let with_photos ~db =
  select ()
  |> Query.where
       Expr.(
         in_ id
           (Query.select [ Table.Question.form_id ] ~from:Table.Question.table
           |> Query.where
                (Table.Question.kind
                = s Wire.Form.Question.Kind.(codec.encode Photos))))
  |> collect db Result.ok

let profile ~db =
  select () |> Query.where (Expr.is_not_null named) |> collect db Result.ok

let builtin ~db name =
  select () |> Query.where Expr.(named = s name) |> collect db Result.ok

let of_events ~db events =
  select () |> Query.where (event_in events) |> collect db Result.ok

let ids_of_events events =
  Query.select Expr.[ id ] ~from:table |> Query.where (event_in events)

let ids_of_other_events events =
  Query.select Expr.[ id ] ~from:table
  |> Query.where Expr.(is_not_null event_id && not (event_in events))

let ids_asking user =
  Query.select Expr.[ id ] ~from:table
  |> Query.where
       Expr.(
         is_null event_id
         || in_ event_id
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
  Query.select Expr.[ id ] ~from:table |> Query.where (Expr.is_not_null named)

let insert ~db (form : Domain.Form.(draft t)) heading =
  Query.insert ~table
    ~values:
      (Expr.(title := i (Domain.Localised.Id.to_int heading))
      ::
      (match form.place with
      | Builtin name -> [ Expr.(named := s name) ]
      | Event e -> [ Expr.(event_id := i (Domain.Event.Id.to_int e)) ]
      | Alone -> []))
  |> Sql.insert db
  |> Lwt_result.map Domain.Form.Id.of_int

let delete ~db form =
  Query.delete ~from:table |> Query.where (by_id form) |> exec db
