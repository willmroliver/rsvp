open Persistence.Sqlite3
open Common
module Service = Core.Admin.User_tags.Make (Context) (Stores)

let create =
  Households.chosen
    (Wire.Household.decode_chosen Wire.Tag.tag Wire.Tag.id_codec)
    ~notice:(fun l -> l.notice.tags_saved)
    Service.create

let delete =
  Households.chosen
    (Wire.Household.decode_chosen Wire.Tag.tag Wire.Tag.id_codec)
    ~notice:(fun l -> l.notice.tags_saved)
    Service.delete

let update =
  In.admin @@ fun by ->
  In.param Path.admin_household_tags @@ fun id ->
  In.form
  @@ In.load (fun ctx -> Households.Service.get ctx ~by id)
  @@ fun (v : Core.Admin.Households.view) ->
  pipe
    (Wire.Tag.decode_held
       (List.map Domain.User.id (Proof.Lists.to_list v.profile.household.users)))
    (fun ctx held -> Service.update ctx ~by id held)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.tags_saved)
       (Path.link Path.admin_household id)
