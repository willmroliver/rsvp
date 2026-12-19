open Platform.Service
open Port
open Domain
module Lists = Platform.Proof.Lists

let ( let* ) = Lwt_result.bind

module Make
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Event_users : Stores.Event_users with type db = Context.db
    end) =
struct
  open Context

  let update ctx id events =
    let* h = S.Households.get ~db:ctx.db id in
    S.Event_users.replace ~db:ctx.db
      (List.map (fun (u : _ User.t) -> u.id) (Lists.to_list h.users))
      events
end
