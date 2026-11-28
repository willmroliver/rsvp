open Sql
module D = Domain
module T = Table

type db = Caqti_lwt.connection

let all ~db questions =
  let* responses = T.Response.all ~db in
  let* answers = T.Answer.all ~db questions in
  Lwt_result.return (responses, answers)

let of_household ~db questions h =
  let users = T.User.of_household_ids h in
  let* responses = T.Response.of_users ~db users in
  let* answers = T.Answer.of_users ~db questions users in
  Lwt_result.return (responses, answers)

let of_question = T.Answer.of_question

let revise ~db q ~dropping =
  transaction db (fun () ->
      let* () =
        each (fun (D.Answer.Answer a) -> T.Answer.delete ~db a.user q) dropping
      in
      T.Question.revise ~db q)

let within owned = T.Question.in_forms (T.Form.ids owned)

let submit ~db (sub : D.Rsvp.submission) =
  transaction db (fun () ->
      let* () =
        each
          (fun u ->
            let* () = T.Response.delete_of_user ~db u in
            T.Answer.delete_within ~db u (within T.Form.event_owned))
          sub.users
      in
      let* () = each (T.Response.insert ~db) sub.responses in
      T.Answer.insert ~db sub.answers)

let save_profile ~db u answers =
  transaction db (fun () ->
      let* () = T.Answer.delete_within ~db u (within T.Form.profile_owned) in
      T.Answer.insert ~db answers)
