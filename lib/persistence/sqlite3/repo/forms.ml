open Sql
module D = Domain
module T = Table

type db = Caqti_lwt.connection

let assemble ~db (f : D.Form.id D.Form.form) =
  let* questions = T.Question.of_form ~db f.id in
  Lwt_result.return { f with questions }

let many ~db forms = Lwt_result.bind forms (map (assemble ~db))
let get ~db f = Lwt_result.bind (T.Form.get ~db f) (assemble ~db)
let all ~db = many ~db (T.Form.all ~db)
let of_event ~db e = many ~db (T.Form.of_event ~db e)
let profile ~db = many ~db (T.Form.where ~db T.Form.profile_owned)

let of_household ~db h =
  many ~db (T.Form.where ~db (T.Form.owned_by (T.Invitation.event_ids h)))

let builtin ~db name =
  let* found = T.Form.builtin ~db name in
  match found with
  | Some f -> Lwt_result.map Option.some (assemble ~db f)
  | None -> Lwt_result.return None

let insert = T.Form.insert
let rename = T.Form.rename
let delete = T.Form.delete
