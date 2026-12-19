open Platform.Service
open Port
open Domain

let ( let* ) = Lwt_result.bind

module Make
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Passkeys : Stores.Passkeys with type db = Context.db
    end) =
struct
  open Context

  let list ctx user = S.Passkeys.of_user ~db:ctx.db user

  let create ctx verified (p : Passkey.draft Passkey.t) =
    let* passkeys = S.Passkeys.of_user ~db:ctx.db p.user in
    match (passkeys, verified) with
    | [], _ | _, Some _ -> S.Passkeys.insert ~db:ctx.db p
    | _ :: _, None ->
        Lwt_result.fail
          (Error.Conflict "verify with a passkey before adding another")

  let update ctx (p : Passkey.id Passkey.t) =
    let* () = S.Passkeys.update ~db:ctx.db p in
    Lwt_result.return p.id

  let delete ctx ~by id =
    if by = id then
      Lwt_result.fail
        (Error.Conflict "an admin cannot reset their own passkeys")
    else
      let* h = S.Households.of_user ~db:ctx.db id in
      let* () = S.Passkeys.delete ~db:ctx.db id in
      Lwt_result.return h.id
end
