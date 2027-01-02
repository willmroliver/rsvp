open Sql

type db = Caqti_lwt.connection

let fill questions (f : Domain.Form.(id t)) =
  { f with questions = under f.id questions }

let assemble ~db rows =
  let* texts =
    Texts.of_ids ~db
      (List.map (fun (t, _) -> Domain.Localised.Id.of_int t) rows)
  in
  let* forms =
    Lwt.return
      (corrupt (Encoding.Decode.all (List.map (Form.decode texts) rows)))
  in
  Lwt_result.map
    (fun questions -> List.map (fill questions) forms)
    (Questions.of_forms ~db
       (List.map (fun (f : _ Domain.Form.t) -> f.id) forms))

let get ~db f =
  let* row = Form.get ~db f in
  let* forms = assemble ~db [ row ] in
  Lwt.return (Option.to_result ~none:Error.Not_found (List.nth_opt forms 0))

let list ~db = Lwt_result.bind (Form.list ~db) (assemble ~db)
let of_ids ~db ids = Lwt_result.bind (Form.of_ids ~db ids) (assemble ~db)
let asking = Form.asking
let with_photos ~db = Lwt_result.bind (Form.with_photos ~db) (assemble ~db)
let profile ~db = Lwt_result.bind (Form.profile ~db) (assemble ~db)

let of_events ~db events =
  Lwt_result.bind (Form.of_events ~db events) (assemble ~db)
  |> Lwt_result.map
       (List.filter_map (fun (f : _ Domain.Form.t) ->
            match f.place with
            | Event e -> Some (e, f)
            | Builtin _ | Alone -> None))

let builtin ~db name =
  Lwt_result.map
    (fun forms -> List.nth_opt forms 0)
    (Lwt_result.bind (Form.builtin ~db name) (assemble ~db))

let insert ~db (form : Domain.Form.(draft t)) =
  transaction db (fun () ->
      let* title = Texts.insert ~db form.title in
      Form.insert ~db form title)

let update ~db form name =
  let* title, _ = Form.get ~db form in
  Texts.update ~db { id = Domain.Localised.Id.of_int title; text = name }

let delete ~db form =
  transaction db (fun () ->
      let* () = Form.delete ~db form in
      Texts.delete_unused ~db)
