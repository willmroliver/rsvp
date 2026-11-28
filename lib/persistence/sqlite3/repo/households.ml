open Sql
module D = Domain
module T = Table

type db = Caqti_lwt.connection

let assemble ~db (h, settings) =
  let* users = T.User.of_household ~db h in
  let* events = T.Invitation.events ~db h in
  match D.Household.make h settings users events with
  | Some h -> Lwt_result.return h
  | None -> Lwt_result.fail (Error.Backend "household outside its seats")

let get ~db h = Lwt_result.bind (T.Household.get ~db h) (assemble ~db)
let of_user ~db u = Lwt_result.bind (T.User.household ~db u) (get ~db)
let all ~db = Lwt_result.bind (T.Household.all ~db) (map (assemble ~db))

let page ~db args =
  let* page = T.Household.page ~db args in
  let* items = map (assemble ~db) page.items in
  Lwt_result.return { page with items }

let create ~db founder =
  transaction db (fun () ->
      let* h = T.Household.insert ~db D.Household.default in
      let* _ = T.User.insert ~db h founder in
      Lwt_result.return h)

let join ~db (j : D.Household.joining) =
  transaction db (fun () ->
      let* h = get ~db j.household in
      match D.Household.join h j.user with
      | Some _ -> T.User.insert ~db j.household j.user
      | None -> Lwt_result.fail (Error.Conflict "no seats left"))

let update ~db (h : D.Household.t) =
  transaction db (fun () ->
      let* current = get ~db h.id in
      match D.Household.update current h.settings with
      | Some _ -> T.Household.update ~db h.id h.settings
      | None -> Lwt_result.fail (Error.Conflict "fewer seats than guests"))

let delete = T.Household.delete
