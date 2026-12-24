open Port
open Domain
module Lists = Proof.Lists
open Lwt_result.Syntax

module Make
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Event_users : Stores.Event_users with type db = Context.db
    end) =
struct
  open Context

  let update ctx ~by:(_ : User.admin) id events =
    let* h = S.Households.get ~db:ctx.db id in
    S.Event_users.replace ~db:ctx.db
      (List.map User.id (Lists.to_list h.users))
      events
end
