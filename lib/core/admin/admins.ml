open Platform.Service
open Port
open Domain
module Lists = Platform.Proof.Lists

let ( let* ) = Lwt_result.bind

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
    let* links = S.Links.list ~db:ctx.db in
    Lwt_result.return
      (List.concat_map
         (fun (l : Auth.id Auth.link) ->
           List.filter_map
             (fun (u : _ User.t) -> if u.admin then Some (u, l) else None)
             (Lists.to_list l.users))
         links)

  let admit ctx user =
    let* households = S.Households.list ~db:ctx.db in
    match
      List.filter (fun (u : _ User.t) -> u.admin) (Household.users households)
    with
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
