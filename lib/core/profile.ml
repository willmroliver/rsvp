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
      module Responses : Stores.Responses with type db = Context.db
    end) =
struct
  module H = S.Households
  module G = S.Users
  module F = S.Forms
  module R = S.Responses
  open Context
  module P = Stores.Profile_questions (F) (R)

  let load ctx (link : _ Auth.link) : Admin.profile io =
    let* full = H.get ~db:ctx.db link.household in
    let* household =
      Lwt.return
        (Auth.household full link |> Option.to_result ~none:Error.Not_found)
    in
    let* questions = P.questions ~db:ctx.db in
    let* answers = P.answers ~db:ctx.db questions link.household in
    Lwt_result.return ({ household; questions; answers } : Admin.profile)

  let questions ctx = P.questions ~db:ctx.db

  let update ctx (link : _ Auth.link) id ((user : User.draft User.user), answers)
      =
    let* full = H.get ~db:ctx.db link.household in
    let* h =
      Lwt.return
        (Auth.household full link |> Option.to_result ~none:Error.Not_found)
    in
    match Household.user h id with
    | Some g ->
        let id = g.id in
        let* () = G.update ~db:ctx.db { user with id } in
        R.save_profile ~db:ctx.db id answers
    | None -> Lwt_result.fail Error.Not_found

  let readdress ctx (link : _ Auth.link) address =
    let* h = H.get ~db:ctx.db link.household in
    match Household.update h { h.settings with address } with
    | Some h -> H.update ~db:ctx.db h
    | None -> Lwt_result.fail (Error.Conflict "household outside its seats")
end
