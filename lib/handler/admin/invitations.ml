open Persistence.Sqlite3
open Common
module Service = Core.Admin.Invitations.Make (Context) (Stores)

let update =
  In.admin @@ fun by ->
  In.param Path.admin_household_invitations @@ fun id ->
  In.form
  @@ pipe Wire.Household.decode_invited (fun ctx events ->
      Service.update ctx ~by id events)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.invitations_saved)
       (Path.link Path.admin_household id)
