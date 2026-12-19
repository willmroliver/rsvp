open Platform.Service
open Port
open Domain

let ( let* ) = Lwt_result.bind

module Make
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Links : Stores.Links with type db = Context.db
    end) =
struct
  open Context

  let taken =
    Error.Conflict "a link needs people from this household without one"

  let get ctx id = S.Links.get ~db:ctx.db id

  let create ctx id users =
    let* h = S.Households.get ~db:ctx.db id in
    let* links = S.Links.of_household ~db:ctx.db id in
    match Auth.make h ~links users with
    | Some l -> S.Links.insert ~db:ctx.db l
    | None -> Lwt_result.fail taken

  let update ctx id users =
    let* l = S.Links.get ~db:ctx.db id in
    let* h = S.Households.get ~db:ctx.db l.household in
    let* links = S.Links.of_household ~db:ctx.db h.id in
    match Auth.rescope h ~links l users with
    | Some l' ->
        let* () = S.Links.update ~db:ctx.db l' in
        Lwt_result.return h.id
    | None -> Lwt_result.fail taken

  let delete ctx id =
    let* l = S.Links.get ~db:ctx.db id in
    let* () = S.Links.delete ~db:ctx.db id in
    Lwt_result.return l.household
end
