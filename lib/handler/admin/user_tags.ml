open Persistence.Sqlite3
open Common
module Service = Core.Admin.User_tags.Make (Context) (Stores)

let create_chosen =
  Households.chosen
    (Wire.Household.decode_chosen Wire.Household.tag Wire.Tag.id_codec)
    ~notice:(fun l -> l.notice.tags_saved)
    Service.create

let delete_chosen =
  Households.chosen
    (Wire.Household.decode_chosen Wire.Household.tag Wire.Tag.id_codec)
    ~notice:(fun l -> l.notice.tags_saved)
    Service.delete

let update =
  In.admin @@ fun access ->
  In.param Path.admin_household_tags @@ fun id ->
  In.form
  @@ In.load (fun ctx -> Households.Service.get ctx ~access id)
  @@ fun (v : Core.Admin.Households.view) ->
  pipe
    (Wire.Tag.decode_user_tags
       (List.map Domain.User.id (Proof.Lists.to_list v.profile.household.users)))
    (fun ctx user_tags -> Service.update ctx ~access id user_tags)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.tags_saved)
       (Path.link Path.admin_household id)
