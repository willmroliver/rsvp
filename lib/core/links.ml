open Platform.Service
open Port
open Domain
open Lwt_result.Syntax

module Make
    (Context : Context)
    (S : sig
      module Links : Stores.Links with type db = Context.db
      module Passkeys : Stores.Passkeys with type db = Context.db
    end) =
struct
  open Context

  let get ctx id = S.Links.get ~db:ctx.db id
  let of_email ctx email = S.Links.of_email ~db:ctx.db email

  let identify ctx id user =
    let* l = get ctx id in
    let+ key =
      match user with
      | Some (u, Some k) ->
          Lwt_result.ok
            (Lwt.map Result.to_option (S.Passkeys.get ~db:ctx.db u k))
      | Some (_, None) | None -> Lwt_result.return None
    in
    ( l,
      Option.map
        (fun u -> (u, key))
        (Option.bind user (fun (u, _) -> Auth.user l u)) )
end
