open Sql
module D = Domain
module T = Table

type db = Caqti_lwt.connection

let assemble ~db (l, h) =
  let* users = T.Link_user.users ~db l in
  Lwt_result.return (D.Auth.stored l h users)

let get ~db l = Lwt_result.bind (T.Link.get ~db l) (assemble ~db)

let of_household ~db h =
  Lwt_result.bind (T.Link.of_household ~db h) (map (assemble ~db))

let insert ~db (l : D.Auth.draft D.Auth.link) =
  transaction db (fun () ->
      let* id = T.Link.insert ~db l.household in
      let* () = T.Link_user.replace ~db id l.users in
      Lwt_result.return id)

let update ~db (l : D.Auth.id D.Auth.link) =
  transaction db (fun () -> T.Link_user.replace ~db l.id l.users)

let delete = T.Link.delete
