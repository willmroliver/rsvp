open Port
open Domain
open Lwt_result.Syntax

module Make
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Passkeys : Stores.Passkeys with type db = Context.db
      module Users : Stores.Users with type db = Context.db
      module Links : Stores.Links with type db = Context.db
    end) =
struct
  open Context

  let list ctx user = S.Passkeys.of_user ~db:ctx.db user

  let create ctx verified (p : Passkey.(draft t)) =
    let* passkeys = S.Passkeys.of_user ~db:ctx.db p.user in
    match (passkeys, verified) with
    | [], _ | _, Some _ ->
        let* id = S.Passkeys.insert ~db:ctx.db p in
        let+ () = S.Users.update_sign_in ~db:ctx.db p.user Passkey in
        id
    | _ :: _, None ->
        Lwt_result.fail
          (Error.Conflict "verify with a passkey before adding another")

  let update ctx (p : Passkey.(id t)) =
    let* () = S.Passkeys.update ~db:ctx.db p in
    Lwt_result.return p.id

  let owned ctx user =
    let* person = S.Links.of_user ~db:ctx.db user in
    let+ passkeys = S.Passkeys.of_user ~db:ctx.db user in
    (person, passkeys)

  let delete ctx ~(access : User.admin) id =
    if (access :> User.id) = id then
      Lwt_result.fail (Error.Conflict "an admin cannot reset their own sign-in")
    else
      let* h = S.Households.of_user ~db:ctx.db id in
      let* () = S.Passkeys.delete ~db:ctx.db id in
      let* () = S.Users.update_sign_in ~db:ctx.db id Link in
      Lwt_result.return h.id
end
