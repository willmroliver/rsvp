open Platform.Service
open Port
open Domain
module Lists = Platform.Proof.Lists

let ( let* ) = Lwt_result.bind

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

  let questions ctx = Lwt_result.map Form.questions (S.Forms.profile ~db:ctx.db)

  let create ctx id user =
    let* h = S.Households.get ~db:ctx.db id in
    let* event_users =
      S.Event_users.of_users ~db:ctx.db
        (List.map (fun (u : _ User.t) -> u.id) (Lists.to_list h.users))
    in
    S.Households.join ~db:ctx.db (Household.join h user)
      (Households.invited event_users)

  let update ctx id ((user : User.draft User.t), answers) =
    let* h = S.Households.of_user ~db:ctx.db id in
    let* () = S.Users.update ~db:ctx.db { user with id } in
    let* () = S.Answers.save_profile ~db:ctx.db id answers in
    Lwt_result.return h.id

  let promote ctx id =
    let* h = S.Households.of_user ~db:ctx.db id in
    let* () = S.Users.promote ~db:ctx.db id in
    Lwt_result.return h.id

  let demote ctx ~by id =
    if by = id then
      Lwt_result.fail (Error.Conflict "an admin cannot remove their own admin")
    else
      let* h = S.Households.of_user ~db:ctx.db id in
      let* () = S.Users.demote ~db:ctx.db id in
      Lwt_result.return h.id

  let delete ctx id =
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
