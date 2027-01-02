open Petrol
open Petrol.Sqlite3
open Sql
module T = Table.Event_user
module Errors = Encoding.Error

let decode (event_id, (response, user)) =
  let open Encoding.Decode in
  let+ user = User.decode user
  and+ response =
    Option.fold ~none:(Ok None)
      ~some:(fun v ->
        Result.map Option.some (Wire.Event.response_codec.decode v))
      response
    |> Result.map_error (fun m -> Errors.one "response" (Invalid m))
  in
  (Domain.Event.Id.of_int event_id, user, response)

let select () =
  let users, key, user = User.joined () in
  Query.select Expr.(T.event_id :: nullable T.response :: user) ~from:T.table
  |> Query.join users ~on:Expr.(T.user_id = key)

let users ids = one_of T.user_id (List.map Domain.User.Id.to_int ids)
let events ids = one_of T.event_id (List.map Domain.Event.Id.to_int ids)
let list ~db = select () |> collect db decode
let of_users ~db ids = select () |> Query.where (users ids) |> collect db decode

let of_event ~db e =
  select ()
  |> Query.where Expr.(T.event_id = i (Domain.Event.Id.to_int e))
  |> collect db decode

let insert ~db u e =
  Query.insert ~table:T.table
    ~values:
      Expr.
        [
          T.user_id := i (Domain.User.Id.to_int u);
          T.event_id := i (Domain.Event.Id.to_int e);
        ]
  |> Query.on_err `IGNORE |> exec db

let update ~db (r : Domain.Event.user) answer =
  Query.update ~table:T.table
    ~set:Expr.[ T.response := s (Wire.Event.response_codec.encode answer) ]
  |> Query.where
       Expr.(
         T.user_id = i (Domain.User.Id.to_int r.user.id)
         && T.event_id = i (Domain.Event.Id.to_int r.event.id))
  |> exec db

let delete ~db ids chosen =
  Query.delete ~from:T.table
  |> Query.where Expr.(users ids && chosen)
  |> exec db
