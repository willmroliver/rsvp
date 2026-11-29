open Sql
module D = Domain

type db = Caqti_lwt.connection

let fill forms (e : D.Event.id D.Event.t) = { e with forms = under e.id forms }

let list ~db =
  let* events = Event.list ~db in
  Lwt_result.map
    (fun forms -> List.map (fill forms) events)
    (Forms.of_events ~db (List.map (fun (e : _ D.Event.t) -> e.id) events))

let get ~db e =
  let* event = Event.get ~db e in
  Lwt_result.map (fun forms -> fill forms event) (Forms.of_events ~db [ e ])

let insert = Event.insert
let update = Event.update
let delete = Event.delete
