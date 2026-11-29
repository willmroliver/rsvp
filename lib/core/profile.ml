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
  module H = S.Households
  module G = S.Users
  module F = S.Forms
  module A = S.Answers
  open Context
  module P = Stores.Profile_questions (F) (A)

  let ids (link : _ Auth.link) =
    List.map
      (fun (u : _ User.t) -> u.id)
      (Platform.Proof.Lists.to_list link.users)

  let load ctx (link : _ Auth.link) =
    let* household = H.get ~db:ctx.db link.household in
    let* questions = P.questions ~db:ctx.db in
    let* answers = P.answers ~db:ctx.db questions (ids link) in
    Lwt_result.return
      (Admin.profile household questions
         (Platform.Proof.Lists.to_list link.users)
         answers)

  let questions ctx = P.questions ~db:ctx.db

  let update ctx (link : _ Auth.link) id ((user : User.draft User.t), answers) =
    match Auth.user link id with
    | Some g ->
        let* () = G.update ~db:ctx.db { user with id = g.id } in
        A.save_profile ~db:ctx.db g.id answers
    | None -> Lwt_result.fail Error.Not_found

  let readdress ctx (link : _ Auth.link) address =
    let* h = H.get ~db:ctx.db link.household in
    match Household.update h { h.settings with address } with
    | Some h -> H.update ~db:ctx.db h
    | None -> Lwt_result.fail (Error.Conflict "household outside its seats")
end
