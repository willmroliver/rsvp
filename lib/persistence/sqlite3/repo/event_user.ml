open Petrol
open Petrol.Sqlite3
open Sql
open Table.Event_user
module D = Domain
module Errors = Platform.Encoding.Error

type db = Caqti_lwt.connection

let decode (event, (answer, user)) =
  let open Platform.Encoding.Decode in
  let+ user = User.decode user
  and+ response =
    Option.fold ~none:(Ok None)
      ~some:(fun v ->
        Result.map Option.some (Wire.Event.response_codec.decode v))
      answer
    |> Result.map_error (fun m -> Errors.one "response" (Invalid m))
  in
  (D.Event.Id event, user, response)

let select () =
  let users, key, user = User.joined () in
  Query.select Expr.(event_id :: nullable response :: user) ~from:table
  |> Query.join users ~on:Expr.(user_id = key)

let users ids = one_of user_id (List.map D.User.id_to_int ids)
let events ids = one_of event_id (List.map D.Event.id_to_int ids)
let list ~db = select () |> collect db decode
let of_users ~db ids = select () |> Query.where (users ids) |> collect db decode

let of_event ~db e =
  select ()
  |> Query.where Expr.(event_id = i (D.Event.id_to_int e))
  |> collect db decode

let insert ~db u e =
  Query.insert ~table
    ~values:
      Expr.
        [
          user_id := i (D.User.id_to_int u); event_id := i (D.Event.id_to_int e);
        ]
  |> exec db

let update ~db (r : D.Event.user) answer =
  Query.update ~table
    ~set:Expr.[ response := s (Wire.Event.response_codec.encode answer) ]
  |> Query.where
       Expr.(
         user_id = i (D.User.id_to_int r.user.id)
         && event_id = i (D.Event.id_to_int r.event.id))
  |> exec db

let delete ~db ids ~except =
  Query.delete ~from:table
  |> Query.where Expr.(users ids && not (events except))
  |> exec db
