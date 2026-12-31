open Sql

type db = Caqti_lwt.connection

let assemble ~db rows =
  let* users = Link_user.users ~db (List.map fst rows) in
  Lwt_result.return
    (List.filter_map
       (fun (l, h) -> Domain.Auth.stored l h (under l users))
       rows)

let get ~db l =
  let* row = Link.get ~db l in
  let* links = assemble ~db [ row ] in
  Lwt.return (Option.to_result ~none:Error.Not_found (List.nth_opt links 0))

let list ~db = Lwt_result.bind (Link.list ~db) (assemble ~db)

let of_household ~db h =
  Lwt_result.bind (Link.of_household ~db h) (assemble ~db)

let paired ~db users =
  let* ids = Link_user.of_users ~db (List.map Domain.User.id users) in
  let+ links = Lwt_result.bind (Link.within ~db ids) (assemble ~db) in
  List.map
    (fun (u : Domain.User.t) ->
      ( u,
        List.find_map
          (fun l -> Option.map (fun _ -> l) (Domain.Auth.user l u.id))
          links ))
    users

let of_users ~db ids = Lwt_result.bind (User.of_ids ~db ids) (paired ~db)

let of_email ~db e =
  let+ people = Lwt_result.bind (User.of_email ~db e) (paired ~db) in
  List.filter_map (fun (u, l) -> Option.map (fun l -> (u, l)) l) people

let of_user ~db u =
  let* people = of_users ~db [ u ] in
  Lwt.return
    (match people with
    | [ (found, Some l) ] -> Ok (found, l)
    | _ -> Error Error.Not_found)

let unlinked = Link_user.unlinked

let insert ~db (l : Domain.Auth.(draft link)) =
  transaction db (fun () ->
      let* id = Link.insert ~db l.household in
      let* () = Link_user.replace ~db id (Domain.Auth.ids l) in
      Lwt_result.return id)

let update ~db (l : Domain.Auth.(id link)) =
  transaction db (fun () -> Link_user.replace ~db l.id (Domain.Auth.ids l))

let delete = Link.delete
