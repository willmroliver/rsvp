open Port
open Domain
open Lwt_result.Syntax

module Make
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Users : Stores.Users with type db = Context.db
      module Links : Stores.Links with type db = Context.db
    end) =
struct
  open Context

  let links ctx =
    let* admins = S.Users.admins ~db:ctx.db in
    let+ linked = S.Links.of_users ~db:ctx.db (List.map User.id admins) in
    List.filter_map (fun (u, l) -> Option.map (fun l -> (u, l)) l) linked

  let admit ctx user =
    let* admins = S.Users.admins ~db:ctx.db in
    match admins with
    | _ :: _ -> Lwt_result.fail (Error.Conflict "an admin already exists")
    | [] -> (
        let* id = S.Households.create ~db:ctx.db user in
        let* h = S.Households.get ~db:ctx.db id in
        let* () = S.Users.promote ~db:ctx.db h.users.head.id in
        match Auth.make h ~links:[] [ h.users.head.id ] with
        | Some l -> S.Links.insert ~db:ctx.db l
        | None ->
            Lwt_result.fail
              (Error.Conflict "the new admin could not be given a link"))
end
