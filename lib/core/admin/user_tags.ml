open Port
open Domain
module Lists = Proof.Lists
open Lwt_result.Syntax

module Make
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module User_tags : Stores.User_tags with type db = Context.db
    end) =
struct
  open Context

  let users ctx households =
    Lwt_result.map
      (fun hs -> List.map User.id (Household.users hs))
      (S.Households.of_ids ~db:ctx.db (Lists.to_list households))

  let create ctx ~access:(_ : User.admin) households tag =
    let* users = users ctx households in
    S.User_tags.insert ~db:ctx.db users tag

  let delete ctx ~access:(_ : User.admin) households tag =
    let* users = users ctx households in
    S.User_tags.delete ~db:ctx.db users tag

  let update ctx ~access:(_ : User.admin) id user_tags =
    let* h = S.Households.get ~db:ctx.db id in
    S.User_tags.replace ~db:ctx.db
      (List.filter_map
         (fun (u, tags) ->
           Option.map (fun (g : User.t) -> (g.id, tags)) (Household.user h u))
         user_tags)
end
