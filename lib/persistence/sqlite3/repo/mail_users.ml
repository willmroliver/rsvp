open Petrol
open Petrol.Sqlite3
open Sql

type db = Caqti_lwt.connection

let insert = Mail_user.insert
let of_mail = Mail_user.of_mail

let unsent ~db m (audience : Domain.Mail.audience) =
  let unreceived matching =
    Query.select Expr.[ Table.User.id ] ~from:Table.User.table
    |> Query.where
         Expr.(matching && not (in_ Table.User.id (Mail_user.received m)))
    |> collect db (fun (u, ()) -> Ok (Domain.User.Id.of_int u))
  in
  let invited e =
    Query.select Expr.[ Table.Event_user.user_id ] ~from:Table.Event_user.table
    |> Query.where
         Expr.(Table.Event_user.event_id = i (Domain.Event.Id.to_int e))
  in
  let key : Domain.Mail.key -> _ = function
    | Invitees e -> unreceived (Expr.in_ Table.User.id (invited e))
    | Replied (e, response) ->
        unreceived
          (Expr.in_ Table.User.id
             (invited e
             |> Query.where
                  Expr.(
                    Table.Event_user.response
                    = s (Wire.Event.response_codec.encode response))))
    | Unreplied e ->
        unreceived
          (Expr.in_ Table.User.id
             (invited e |> Query.where (Expr.is_null Table.Event_user.response)))
    | Unanswered form ->
        let answered =
          Query.select Expr.[ Table.Answer.user_id ] ~from:Table.Answer.table
          |> Query.where
               (Expr.in_ Table.Answer.question_id (Question.ids_of_form form))
        in
        unreceived
          Expr.(
            (not (in_ Table.User.id answered))
            && in_
                 (i (Domain.Form.Id.to_int form))
                 (Form.ids_asking Table.User.id))
  in
  match audience with
  | Everyone -> unreceived Expr.true_
  | Only keys ->
      let+ chosen = Port.all key (Proof.Lists.to_list keys) in
      List.sort_uniq compare (List.concat chosen)
