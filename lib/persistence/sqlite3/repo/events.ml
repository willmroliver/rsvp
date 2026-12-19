open Sql
module D = Domain

type db = Caqti_lwt.connection

let chronological =
  List.sort (fun (a : _ D.Event.t) (b : _ D.Event.t) ->
      match D.Calendar.compare a.schedule.from b.schedule.from with
      | LT -> -1
      | Eq -> 0
      | GT -> 1)

let fill forms (e : D.Event.id D.Event.t) = { e with forms = under e.id forms }

let assemble ~db rows =
  let* texts = Texts.of_ids ~db (List.concat_map Event.texts rows) in
  let* events =
    Lwt.return
      (corrupt
         (Platform.Encoding.Decode.all (List.map (Event.decode texts) rows)))
  in
  Lwt_result.map
    (fun forms -> List.map (fill forms) events)
    (Forms.of_events ~db (List.map (fun (e : _ D.Event.t) -> e.id) events))

let list ~db =
  Lwt_result.bind (Event.list ~db) (assemble ~db)
  |> Lwt_result.map chronological

let get ~db e =
  let* row = Event.get ~db e in
  let* events = assemble ~db [ row ] in
  Lwt.return (Option.to_result ~none:Error.Not_found (List.nth_opt events 0))

let insert ~db (e : _ D.Event.t) =
  transaction db (fun () ->
      let* title = Texts.insert ~db e.title in
      let* description =
        Option.fold ~none:(Lwt_result.return None)
          ~some:(fun d -> Lwt_result.map Option.some (Texts.insert ~db d))
          e.description
      in
      Event.insert ~db e (title, description))

let update ~db (e : D.Event.id D.Event.t) =
  transaction db (fun () ->
      let* title, (details, _) = Event.get ~db e.id in
      let title = D.Localised.Id title in
      let* () = Texts.update ~db { id = title; text = e.title } in
      let* description =
        match
          (Option.map (fun d -> D.Localised.Id d) details, e.description)
        with
        | Some d, Some text ->
            Lwt_result.map
              (fun () -> Some d)
              (Texts.update ~db { id = d; text })
        | None, Some text -> Lwt_result.map Option.some (Texts.insert ~db text)
        | _, None -> Lwt_result.return None
      in
      let* () = Event.update ~db e (title, description) in
      Texts.delete_unused ~db)

let delete ~db e =
  transaction db (fun () ->
      let* () = Event.delete ~db e in
      Texts.delete_unused ~db)
