open Port
open Domain
open Lwt_result.Syntax

type view = {
  household : Household.t;
  questions : Form.((Question.id, Choice.id) Question.t) list;
  users : (User.t * Form.Answer.t list) list;
}

let view household questions users answers =
  {
    household;
    questions;
    users =
      List.map (fun (u : User.t) -> (u, Form.Answer.of_user u.id answers)) users;
  }

module Make
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Users : Stores.Users with type db = Context.db
      module Forms : Stores.Forms with type db = Context.db
      module Answers : Stores.Answers with type db = Context.db
    end) =
struct
  open Context

  let questions ctx = Lwt_result.map Form.questions (S.Forms.profile ~db:ctx.db)

  let get ctx (link : _ Auth.link) =
    let users = Proof.Lists.to_list link.users in
    let* household = S.Households.get ~db:ctx.db link.household in
    let* questions = questions ctx in
    let* answers =
      S.Answers.of_users ~db:ctx.db questions (List.map User.id users)
    in
    Lwt_result.return (view household questions users answers)

  let update ctx (link : _ Auth.link) ~editor id (changes, answers) =
    match Auth.user link id with
    | Some current -> (
        match User.revise ~editor current changes with
        | Some profile ->
            let* () = S.Users.update ~db:ctx.db current.id profile in
            S.Answers.save_profile ~db:ctx.db current.id answers
        | None ->
            Lwt_result.fail
              (Error.Conflict "only they can change their own details"))
    | None -> Lwt_result.fail Error.Not_found

  let update_language ctx (user : User.t) language =
    S.Users.update ~db:ctx.db user.id { user.profile with language }

  let update_address ctx (link : _ Auth.link) address =
    let* h = S.Households.get ~db:ctx.db link.household in
    S.Households.update ~db:ctx.db
      (Household.update h { h.settings with address })
end
