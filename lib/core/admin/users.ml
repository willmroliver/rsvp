open Port
open Domain
module Lists = Proof.Lists
open Lwt_result.Syntax

module Make
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Users : Stores.Users with type db = Context.db
      module Event_users : Stores.Event_users with type db = Context.db
      module Forms : Stores.Forms with type db = Context.db
      module Answers : Stores.Answers with type db = Context.db
    end) =
struct
  open Context

  let questions ctx ~access:(_ : User.admin) =
    Lwt_result.map Form.questions (S.Forms.profile ~db:ctx.db)

  let create ctx ~access:(_ : User.admin) id user =
    let* h = S.Households.get ~db:ctx.db id in
    let* event_users =
      S.Event_users.of_users ~db:ctx.db
        (List.map User.id (Lists.to_list h.users))
    in
    S.Households.join ~db:ctx.db (Household.join h user)
      (Households.invited event_users)

  let update ctx ~access:(_ : User.admin) id (profile, answers) =
    let* h = S.Households.of_user ~db:ctx.db id in
    let* () = S.Users.update ~db:ctx.db id profile in
    let* () = S.Answers.save_profile ~db:ctx.db id answers in
    Lwt_result.return h.id

  let promote ctx ~access:(_ : User.admin) id =
    let* h = S.Households.of_user ~db:ctx.db id in
    let* () = S.Users.promote ~db:ctx.db id in
    Lwt_result.return h.id

  let demote ctx ~(access : User.admin) id =
    if (access :> User.id) = id then
      Lwt_result.fail (Error.Conflict "an admin cannot remove their own admin")
    else
      let* h = S.Households.of_user ~db:ctx.db id in
      let* () = S.Users.demote ~db:ctx.db id in
      Lwt_result.return h.id

  let delete ctx ~access:(_ : User.admin) id =
    let* h = S.Households.of_user ~db:ctx.db id in
    match Household.remove h id with
    | Some Emptied ->
        let* () = S.Households.delete ~db:ctx.db h.id in
        Lwt_result.return None
    | Some (Remains _) ->
        let* () = S.Users.delete ~db:ctx.db id in
        Lwt_result.return (Some h.id)
    | None -> Lwt_result.fail Error.Not_found
end
