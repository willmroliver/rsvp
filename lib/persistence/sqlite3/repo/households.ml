open Sql

type db = Caqti_lwt.connection

let assemble ~db rows =
  let* users = User.of_households ~db (List.map fst rows) in
  Port.all
    (fun (h, settings) ->
      Lwt.return
        (Option.to_result ~none:(Error.Backend "household without users")
           (Domain.Household.make h settings (under h users))))
    rows

let get ~db h =
  let* row = Household.get ~db h in
  let* households = assemble ~db [ row ] in
  Lwt.return
    (Option.to_result ~none:Error.Not_found (List.nth_opt households 0))

let of_user ~db u = Lwt_result.bind (User.household ~db u) (get ~db)
let list ~db = Lwt_result.bind (Household.list ~db) (assemble ~db)
let of_ids ~db ids = Lwt_result.bind (Household.of_ids ~db ids) (assemble ~db)

let of_users ~db users =
  Lwt_result.bind (Household.of_users ~db users) (assemble ~db)

let page ~db selection args =
  let* page = Household.page ~db selection args in
  let* items = assemble ~db page.items in
  Lwt_result.return { page with items }

let create ~db founder =
  transaction db (fun () ->
      let* h = Household.insert ~db Domain.Household.default in
      let* _ = User.insert ~db h founder in
      Lwt_result.return h)

let join ~db (j : Domain.Household.joining) events =
  transaction db (fun () ->
      let* u = User.insert ~db j.household j.profile in
      let* () = Port.each (fun e -> Event_user.insert ~db u e) events in
      Lwt_result.return u)

let update ~db (h : Domain.Household.t) = Household.update ~db h.id h.settings
let delete = Household.delete
