open Platform.Service
open Port
open Domain

let ( let* ) = Lwt_result.bind

module Make
    (Context : Context)
    (S : sig
      module Events : Stores.Events with type db = Context.db
    end) =
struct
  open Context

  let list ctx () = S.Events.list ~db:ctx.db
  let create ctx event = S.Events.insert ~db:ctx.db event
  let get ctx id = S.Events.get ~db:ctx.db id

  let update ctx language id event =
    let* old = S.Events.get ~db:ctx.db id in
    S.Events.update ~db:ctx.db (Event.update language old event)

  let delete ctx id = S.Events.delete ~db:ctx.db id
end
