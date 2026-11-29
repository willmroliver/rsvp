open Sql
module D = Domain

type db = Caqti_lwt.connection

let list = Answer.list
let of_users = Answer.of_users
let of_question = Answer.of_question

let revise ~db q ~dropping =
  transaction db (fun () ->
      let* () =
        each
          (fun (D.Form.Answer.Answer a) -> Answer.delete ~db a.user q)
          dropping
      in
      Questions.update ~db q)

let save_profile ~db u answers =
  transaction db (fun () ->
      let* () =
        Answer.delete_within ~db [ u ]
          (Question.ids_of_forms (Form.ids_of_profile ()))
      in
      Answer.insert ~db answers)
