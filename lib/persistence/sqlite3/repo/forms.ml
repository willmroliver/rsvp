open Sql
module D = Domain

type db = Caqti_lwt.connection

let fill questions (f : D.Form.id D.Form.t) =
  { f with questions = under f.id questions }

let assemble ~db rows =
  let* texts =
    Texts.of_ids ~db (List.map (fun (t, _) -> D.Localised.Id t) rows)
  in
  let* forms =
    Lwt.return
      (corrupt
         (Platform.Encoding.Decode.all (List.map (Form.decode texts) rows)))
  in
  Lwt_result.map
    (fun questions -> List.map (fill questions) forms)
    (Questions.of_forms ~db (List.map (fun (f : _ D.Form.t) -> f.id) forms))

let get ~db f =
  let* row = Form.get ~db f in
  let* forms = assemble ~db [ row ] in
  Lwt.return (Option.to_result ~none:Error.Not_found (List.nth_opt forms 0))

let list ~db = Lwt_result.bind (Form.list ~db) (assemble ~db)
let profile ~db = Lwt_result.bind (Form.profile ~db) (assemble ~db)

let of_events ~db events =
  let* rows = Form.of_events ~db events in
  Lwt_result.map
    (List.combine (List.map (fun (e, _) -> D.Event.Id e) rows))
    (assemble ~db (List.map snd rows))

let builtin ~db name =
  Lwt_result.map
    (fun forms -> List.nth_opt forms 0)
    (Lwt_result.bind (Form.builtin ~db name) (assemble ~db))

let insert ~db event (form : D.Form.draft D.Form.t) =
  transaction db (fun () ->
      let* title = Texts.insert ~db form.title in
      Form.insert ~db event form title)

let rename ~db form name =
  let* title, _ = Form.get ~db form in
  Texts.update ~db { id = D.Localised.Id title; text = name }

let delete ~db form =
  transaction db (fun () ->
      let* () = Form.delete ~db form in
      Texts.delete_unused ~db)
