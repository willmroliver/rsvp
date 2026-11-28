open Common
open Domain

let ( let* ) = Lwt_result.bind

module Make
    (Context : Context)
    (H : Admin.Households with type db = Context.db)
    (G : Admin.Guests with type db = Context.db)
    (P : Admin.Profiles with type db = Context.db) =
struct
  open Context

  let load ctx party : Admin.profile io =
    let* household = H.get ~db:ctx.db party in
    let* questions = P.questions ~db:ctx.db in
    let* answers = P.answers ~db:ctx.db questions party in
    Lwt_result.return ({ household; questions; answers } : Admin.profile)

  let questions ctx = P.questions ~db:ctx.db

  let update ctx household id ((guest : Guest.draft Guest.guest), answers) =
    let* h = H.get ~db:ctx.db household in
    match Household.guest h id with
    | Some g ->
        let id = g.id in
        let* () = G.update ~db:ctx.db { guest with id } in
        P.save ~db:ctx.db id answers
    | None -> Lwt_result.fail Error.Not_found

  let readdress ctx household address =
    let* h = H.get ~db:ctx.db household in
    match Household.update h { h.settings with address } with
    | Some h -> H.update ~db:ctx.db h
    | None -> Lwt_result.fail (Error.Conflict "household outside its seats")
end
