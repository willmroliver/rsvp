open Persistence.Sqlite3
open Common
module Service = Core.Admin.Invitations.Make (Context) (Stores)

let chosen change =
  In.admin @@ fun by ->
  In.form
  @@ pipe
       ~invalid:(fun fields errors ctx ->
         Lwt_result.map
           (fun v -> Page.Admin.Households.list (Entry.invalid fields errors) v)
           (Households.Service.list ctx ~by
              (Result.value
                 (Encoding.Listing.read fields)
                 ~default:Encoding.Listing.default)))
       Wire.Household.decode_invitation
       (fun ctx (args, households, event) ->
         Lwt_result.map (Fun.const args) (change ctx ~by households event))
  @@ Out.redirect
       ~notice:(fun l -> l.notice.invitations_saved)
       (fun args ->
         Path.with_query
           (Encoding.Listing.encode args)
           (Path.link Path.admin_households ()))

let create = chosen Service.create
let delete = chosen Service.delete

let update =
  In.admin @@ fun by ->
  In.param Path.admin_household_invitations @@ fun id ->
  In.form
  @@ pipe Wire.Household.decode_invited (fun ctx events ->
      Service.update ctx ~by id events)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.invitations_saved)
       (Path.link Path.admin_household id)
