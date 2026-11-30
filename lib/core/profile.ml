open Platform.Service
open Port
open Domain

let ( let* ) = Lwt_result.bind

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
    let users = Platform.Proof.Lists.to_list link.users in
    let* household = S.Households.get ~db:ctx.db link.household in
    let* questions = questions ctx in
    let* answers =
      S.Answers.of_users ~db:ctx.db questions
        (List.map (fun (u : _ User.t) -> u.id) users)
    in
    Lwt_result.return (Admin.profile household questions users answers)

  let update ctx (link : _ Auth.link) id ((user : User.draft User.t), answers) =
    match Auth.user link id with
    | Some u ->
        let* () = S.Users.update ~db:ctx.db { user with id = u.id } in
        S.Answers.save_profile ~db:ctx.db u.id answers
    | None -> Lwt_result.fail Error.Not_found

  let update_language ctx (user : User.id User.t) language =
    S.Users.update ~db:ctx.db { user with language }

  let update_address ctx (link : _ Auth.link) address =
    let* h = S.Households.get ~db:ctx.db link.household in
    match Household.update h { h.settings with address } with
    | Some h -> S.Households.update ~db:ctx.db h
    | None -> Lwt_result.fail (Error.Conflict "household outside its seats")
end
