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

  let users ctx households =
    Lwt_result.map
      (fun hs -> List.map User.id (Household.users hs))
      (S.Households.of_ids ~db:ctx.db (Lists.to_list households))

  let create ctx ~by:(_ : User.admin) households event =
    let* users = users ctx households in
    S.Event_users.insert ~db:ctx.db users event

  let delete ctx ~by:(_ : User.admin) households event =
    let* users = users ctx households in
    S.Event_users.delete ~db:ctx.db users event

  let update ctx ~by:(_ : User.admin) id events =
    let* h = S.Households.get ~db:ctx.db id in
    S.Event_users.replace ~db:ctx.db
      (List.map User.id (Lists.to_list h.users))
      events
end
