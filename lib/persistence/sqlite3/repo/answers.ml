open Sql
module D = Domain

type db = Caqti_lwt.connection

let list = Answer.list
let of_users = Answer.of_users
let of_question = Answer.of_question

let revise ~db q ~dropping =
  transaction db (fun () ->
      let* () =
        Port.each
          (fun (D.Form.Answer.Answer a) -> Answer.delete ~db a.user q)
          dropping
      in
      Questions.update ~db q)

let replace ~db users questions answers =
  transaction db (fun () ->
      let* () = Answer.delete_within ~db users questions in
      Answer.insert ~db answers)

let save ~db users form answers =
  replace ~db users (Question.ids_of_form form) answers

let save_profile ~db u answers =
  replace ~db [ u ] (Question.ids_of_forms (Form.ids_of_profile ())) answers
