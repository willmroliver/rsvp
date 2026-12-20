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

  let identify ctx id user =
    let* l = get ctx id in
    let+ proof =
      match user with
      | Some (u, (Auth.Passkey k as proof)) ->
          Lwt_result.ok
            (Lwt.map
               (function Ok _ -> proof | Error _ -> Auth.Link)
               (S.Passkeys.get ~db:ctx.db u k))
      | Some (_, ((Auth.Link | Auth.Email) as proof)) -> Lwt_result.return proof
      | None -> Lwt_result.return Auth.Link
    in
    ( l,
      Option.bind user (fun (u, _) ->
          Option.map
            (fun u -> (u, proof))
            (Option.bind (Auth.user l u) (Auth.admit proof))) )
end
