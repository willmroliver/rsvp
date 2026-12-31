open Petrol
open Petrol.Sqlite3
open Sql

type db = Caqti_lwt.connection

let insert = Mail_user.insert
let of_mail = Mail_user.of_mail

let unsent ~db m (audience : Domain.Mail.audience) =
  let among within =
    Query.select Expr.[ Table.User.id ] ~from:Table.User.table
    |> Query.where
         Expr.(within && not (in_ Table.User.id (Mail_user.received m)))
    |> collect db (fun (u, ()) -> Ok (Domain.User.Id.of_int u))
  in
  let invited e =
    Query.select Expr.[ Table.Event_user.user_id ] ~from:Table.Event_user.table
    |> Query.where
         Expr.(Table.Event_user.event_id = i (Domain.Event.Id.to_int e))
  in
  let key : Domain.Mail.key -> _ = function
    | Invitees e -> among (Expr.in_ Table.User.id (invited e))
    | Responded (e, response) ->
        among
          (Expr.in_ Table.User.id
             (invited e
             |> Query.where
                  Expr.(
                    Table.Event_user.response
                    = s (Wire.Event.response_codec.encode response))))
    | Unreplied e ->
        among
          (Expr.in_ Table.User.id
             (invited e |> Query.where (Expr.is_null Table.Event_user.response)))
    | Unanswered form ->
        let answered =
          Query.select Expr.[ Table.Answer.user_id ] ~from:Table.Answer.table
          |> Query.where
               (Expr.in_ Table.Answer.question_id (Question.ids_of_form form))
        in
        let* form = Forms.get ~db form in
        let* unanswered = among Expr.(not (in_ Table.User.id answered)) in
        let+ event_users = Event_users.of_users ~db unanswered in
        Domain.Event.asked form event_users Fun.id unanswered
  in
  match audience with
  | Everyone -> among Expr.true_
  | Only keys ->
      let+ chosen = Port.all key (Proof.Lists.to_list keys) in
      List.sort_uniq compare (List.concat chosen)
