open Sql

type db = Caqti_lwt.connection

let with_events ~db rows =
  let* events =
    Events.of_ids ~db
      (List.sort_uniq compare (List.map (fun (e, _, _) -> e) rows))
  in
  Lwt_result.return
    (List.filter_map
       (fun (event, user, response) ->
         Option.map
           (fun event -> ({ user; event; response } : Domain.Event.user))
           (List.find_opt (fun (e : _ Domain.Event.t) -> e.id = event) events))
       rows)

let list ~db = Lwt_result.bind (Event_user.list ~db) (with_events ~db)

let of_users ~db ids =
  Lwt_result.bind (Event_user.of_users ~db ids) (with_events ~db)

let of_event ~db e =
  Lwt_result.bind (Event_user.of_event ~db e) (with_events ~db)

let replace ~db users events =
  transaction db (fun () ->
      let* () =
        Event_user.delete ~db users
          (Petrol.Sqlite3.Expr.not (Event_user.events events))
      in
      let* () =
        Answer.delete_within ~db users
          (Question.ids_of_forms (Form.ids_of_other_events events))
      in
      Port.each
        (fun e -> Port.each (fun u -> Event_user.insert ~db u e) users)
        events)

let insert ~db users e =
  transaction db (fun () ->
      Port.each (fun u -> Event_user.insert ~db u e) users)

let delete ~db users e =
  transaction db (fun () ->
      let* () = Event_user.delete ~db users (Event_user.events [ e ]) in
      Answer.delete_within ~db users
        (Question.ids_of_forms (Form.ids_of_events [ e ])))

let update ~db users answers =
  transaction db (fun () ->
      let* () =
        Port.each
          (fun ((r : Domain.Event.user), response) ->
            let* () = Event_user.update ~db r response in
            Answer.delete_within ~db [ r.user.id ]
              (Question.ids_of_forms (Form.ids_of_events [ r.event.id ])))
          (List.filter_map
             (fun (r : Domain.Event.user) ->
               Option.map (fun response -> (r, response)) r.response)
             users)
      in
      Answer.insert ~db answers)
