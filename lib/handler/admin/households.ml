open Persistence.Sqlite3
open Common

let view config = Page.Admin.Households.view (sign_in config)

module Service = Core.Admin.Households.Make (Context) (Stores)

let list =
  In.query
  @@ pipe Platform.Service.Listing.decode Service.list
  @@ Out.html Page.Admin.Households.list

let new_ =
  Out.static (Page.Admin.Households.create (Entry.of_values Wire.User.defaults))

let create =
  In.form
  @@ pipe
       ~invalid:(Invalid.page Page.Admin.Households.create)
       Wire.User.decode Service.create
  @@ Out.to_route ~notice:(fun l -> l.notice.guest_added) Path.admin_household

let show config =
  In.param Path.admin_household
  @@ pipe Result.ok Service.get
  @@ Out.html (view config Viewing)

let update config =
  In.param Path.admin_household @@ fun id ->
  In.form
  @@ pipe
       ~invalid:
         (Invalid.load
            (fun ctx -> Service.get ctx id)
            (fun v s -> view config (Open (Settings, s)) v))
       Wire.Household.decode
       (fun ctx settings -> Service.update ctx id settings)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.saved)
       (Path.link Path.admin_household id)

let delete =
  In.param Path.admin_household_delete @@ fun id ->
  In.form
  @@ pipe (fun _ -> Ok id) Service.delete
  @@ Out.to_path
       ~notice:(fun l -> l.notice.household_deleted)
       (Path.link Path.admin_households ())
