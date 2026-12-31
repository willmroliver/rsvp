open Sql

type db = Caqti_lwt.connection

let fill forms (e : Domain.Event.(id t)) = { e with forms = under e.id forms }

let assemble ~db rows =
  let* texts = Texts.of_ids ~db (List.concat_map Event.texts rows) in
  let* events =
    Lwt.return
      (corrupt (Encoding.Decode.all (List.map (Event.decode texts) rows)))
  in
  Lwt_result.map
    (fun forms -> List.map (fill forms) events)
    (Forms.of_events ~db (List.map (fun (e : _ Domain.Event.t) -> e.id) events))

let list ~db = Lwt_result.bind (Event.list ~db) (assemble ~db)
let of_ids ~db ids = Lwt_result.bind (Event.of_ids ~db ids) (assemble ~db)

let get ~db e =
  let* row = Event.get ~db e in
  let* events = assemble ~db [ row ] in
  Lwt.return (Option.to_result ~none:Error.Not_found (List.nth_opt events 0))

let insert ~db (e : _ Domain.Event.t) =
  transaction db (fun () ->
      let* title = Texts.insert ~db e.title in
      let* description = Texts.save ~db None e.description in
      Event.insert ~db e (title, description))

let update ~db (e : Domain.Event.(id t)) =
  transaction db (fun () ->
      let* title, (details, _) = Event.get ~db e.id in
      let title = Domain.Localised.Id.of_int title in
      let* () = Texts.update ~db { id = title; text = e.title } in
      let* description =
        Texts.save ~db
          (Option.map Domain.Localised.Id.of_int details)
          e.description
      in
      let* () = Event.update ~db e (title, description) in
      Texts.delete_unused ~db)

let delete ~db e =
  transaction db (fun () ->
      let* () = Event.delete ~db e in
      Texts.delete_unused ~db)
