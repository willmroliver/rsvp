open Sql
module T = Table

type db = Caqti_lwt.connection

let set ~db h events =
  transaction db (fun () ->
      let* () = T.Invitation.replace ~db h events in
      let users = T.User.of_household_ids h
      and invited = T.Invitation.event_ids h in
      let* () = T.Response.prune ~db ~users ~invited in
      T.Answer.prune ~db ~users
        ~questions:
          (T.Question.in_forms (T.Form.ids (T.Form.not_owned_by invited))))
