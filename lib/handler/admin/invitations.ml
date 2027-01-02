open Persistence.Sqlite3
open Common
module Service = Core.Admin.Invitations.Make (Context) (Stores)

let create =
  Households.apply
    (Wire.Household.decode_change Wire.Household.event Wire.Event.id_codec)
    ~notice:(fun l -> l.notice.invitations_saved)
    Service.create

let delete =
  Households.apply
    (Wire.Household.decode_change Wire.Household.event Wire.Event.id_codec)
    ~notice:(fun l -> l.notice.invitations_saved)
    Service.delete
