open Persistence.Sqlite3
open Common
module Service = Core.Admin.Invitations.Make (Context) (Stores)

let create_chosen =
  Households.chosen
    (Wire.Household.decode_chosen Wire.Household.event Wire.Event.id_codec)
    ~notice:(fun l -> l.notice.invitations_saved)
    Service.create

let delete_chosen =
  Households.chosen
    (Wire.Household.decode_chosen Wire.Household.event Wire.Event.id_codec)
    ~notice:(fun l -> l.notice.invitations_saved)
    Service.delete

let one route change =
  In.admin @@ fun access ->
  In.param route @@ fun id ->
  In.form
  @@ pipe Wire.Household.decode_invitation (fun ctx event ->
      change ctx ~access (Proof.Lists.singleton id) event)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.invitations_saved)
       (Path.link Path.admin_household id)

let create = one Path.admin_household_invitations Service.create
let delete = one Path.admin_household_invitations_delete Service.delete
