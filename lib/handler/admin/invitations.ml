open Persistence.Sqlite3
open Common
module Service = Core.Admin.Invitations.Make (Context) (Stores)

let create =
  Households.chosen
    (Wire.Household.decode_chosen Wire.Event.tag Wire.Event.id_codec)
    ~notice:(fun l -> l.notice.invitations_saved)
    Service.create

let delete =
  Households.chosen
    (Wire.Household.decode_chosen Wire.Event.tag Wire.Event.id_codec)
    ~notice:(fun l -> l.notice.invitations_saved)
    Service.delete

let update =
  In.admin @@ fun by ->
  In.param Path.admin_household_invitations @@ fun id ->
  In.form
  @@ pipe Wire.Household.decode_invited (fun ctx events ->
      Service.update ctx ~by id events)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.invitations_saved)
       (Path.link Path.admin_household id)
