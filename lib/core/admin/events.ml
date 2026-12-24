open Port
open Domain
open Lwt_result.Syntax

module Make
    (Context : Context)
    (S : sig
      module Events : Stores.Events with type db = Context.db
    end) =
struct
  open Context

  let list ctx ~by:(_ : User.admin) () = S.Events.list ~db:ctx.db
  let create ctx ~by:(_ : User.admin) event = S.Events.insert ~db:ctx.db event
  let get ctx ~by:(_ : User.admin) id = S.Events.get ~db:ctx.db id

  let update ctx ~by:(_ : User.admin) language id event =
    let* old = S.Events.get ~db:ctx.db id in
    S.Events.update ~db:ctx.db (Event.update language old event)

  let delete ctx ~by:(_ : User.admin) id = S.Events.delete ~db:ctx.db id
end
