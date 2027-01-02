open Port
open Domain

module Make
    (Context : Context)
    (S : sig
      module Tags : Stores.Tags with type db = Context.db
    end) =
struct
  open Context

  let list ctx ~access:(_ : User.admin) () = S.Tags.list ~db:ctx.db
  let create ctx ~access:(_ : User.admin) tag = S.Tags.insert ~db:ctx.db tag

  let update ctx ~access:(_ : User.admin) id (tag : Tag.(draft t)) =
    S.Tags.update ~db:ctx.db { tag with id }

  let delete ctx ~access:(_ : User.admin) id = S.Tags.delete ~db:ctx.db id
end
