open Sql
module D = Domain

type db = Caqti_lwt.connection

let questions ~db (forms : D.Form.id D.Form.t list) =
  Question.of_forms ~db (List.map (fun (f : _ D.Form.t) -> f.id) forms)

let fill questions (f : D.Form.id D.Form.t) =
  { f with questions = under f.id questions }

let many ~db forms =
  let* forms = forms in
  Lwt_result.map
    (fun questions -> List.map (fill questions) forms)
    (questions ~db forms)

let get ~db f =
  let* form = Form.get ~db f in
  Lwt_result.map (fun questions -> fill questions form) (questions ~db [ form ])

let list ~db = many ~db (Form.list ~db)
let profile ~db = many ~db (Form.profile ~db)

let of_events ~db events =
  let* rows = Form.of_events ~db events in
  Lwt_result.map
    (fun questions -> List.map (fun (e, f) -> (e, fill questions f)) rows)
    (questions ~db (List.map snd rows))

let builtin ~db name =
  let* found = Form.builtin ~db name in
  Option.fold ~none:(Lwt_result.return None)
    ~some:(fun form ->
      Lwt_result.map
        (fun questions -> Some (fill questions form))
        (questions ~db [ form ]))
    found

let insert = Form.insert
let rename = Form.rename
let delete = Form.delete
