open Port
open Domain
module Lists = Proof.Lists
open Lwt_result.Syntax

type listing = {
  term : Text.t option;
  users : Photo.user Encoding.Listing.page;
}

module Make
    (Context : Context)
    (S : sig
      module Photo_users : Stores.Photo_users with type db = Context.db
    end) =
struct
  open Context

  let list ctx ~access:(_ : User.admin) photo term args =
    let+ users = S.Photo_users.list ~db:ctx.db photo term args in
    { term; users }

  let create ctx ~access:(_ : User.admin) photo users =
    S.Photo_users.insert ~db:ctx.db photo (Lists.to_list users)

  let delete ctx ~access:(_ : User.admin) photo users =
    S.Photo_users.delete ~db:ctx.db photo (Lists.to_list users)
end
