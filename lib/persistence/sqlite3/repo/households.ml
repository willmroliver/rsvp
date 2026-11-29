open Sql
module D = Domain

type db = Caqti_lwt.connection

let assemble ~db rows =
  let* users = User.of_households ~db (List.map fst rows) in
  map
    (fun (h, settings) ->
      Lwt.return
        (Option.to_result ~none:(Error.Backend "household outside its seats")
           (D.Household.make h settings (under h users))))
    rows

let get ~db h =
  let* row = Household.get ~db h in
  let* households = assemble ~db [ row ] in
  Lwt.return
    (Option.to_result ~none:Error.Not_found (List.nth_opt households 0))

let of_user ~db u = Lwt_result.bind (User.household ~db u) (get ~db)
let list ~db = Lwt_result.bind (Household.list ~db) (assemble ~db)

let page ~db args =
  let* page = Household.page ~db args in
  let* items = assemble ~db page.items in
  Lwt_result.return { page with items }

let create ~db founder =
  transaction db (fun () ->
      let* h = Household.insert ~db D.Household.default in
      let* _ = User.insert ~db h founder in
      Lwt_result.return h)

let join ~db (j : D.Household.joining) events =
  transaction db (fun () ->
      let* h = get ~db j.household in
      match D.Household.join h j.user with
      | Some _ ->
          let* u = User.insert ~db j.household j.user in
          let* () = each (fun e -> Event_user.insert ~db u e) events in
          Lwt_result.return u
      | None -> Lwt_result.fail (Error.Conflict "no seats left"))

let update ~db (h : D.Household.t) =
  transaction db (fun () ->
      let* current = get ~db h.id in
      match D.Household.update current h.settings with
      | Some _ -> Household.update ~db h.id h.settings
      | None -> Lwt_result.fail (Error.Conflict "fewer seats than guests"))

let delete = Household.delete
