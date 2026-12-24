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
          Lwt.map
            (function
              | Ok _ -> Ok proof
              | Error Error.Not_found -> Ok Auth.Link
              | Error e -> Error e)
            (S.Passkeys.get ~db:ctx.db u k)
      | Some (_, ((Auth.Link | Auth.Email) as proof)) -> Lwt_result.return proof
      | None -> Lwt_result.return Auth.Link
    in
    let admitted =
      let open Option.Syntax in
      let* u, _ = user in
      let* u = Auth.user l u in
      match Auth.admit proof u with
      | Admitted -> Some (u, proof)
      | Moved_on -> None
    in
    (l, admitted)
end
