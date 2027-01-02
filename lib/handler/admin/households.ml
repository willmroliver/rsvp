open Persistence.Sqlite3
open Common

let view config = Page.Admin.Households.view (sign_in config)

module Service = Core.Admin.Households.Make (Context) (Stores)

let list =
  In.admin @@ fun access ->
  In.query
  @@ pipe Wire.Household.decode_query (fun ctx (q : Wire.Household.query) ->
      Lwt_result.map
        (fun v -> (v, q))
        (Service.list ctx ~access q.selection q.args))
  @@ Out.html (fun (v, q) ->
      Page.Admin.Households.list
        (Entry.of_values (Wire.Household.encode_query q))
        v)

let listed q =
  Path.with_query
    (Wire.Household.encode_query q)
    (Path.link Path.admin_households ())

let select =
  In.admin @@ fun access ->
  In.form
  @@ pipe Wire.Household.decode_select
       (fun ctx ((q : Wire.Household.query), extent) ->
         match extent with
         | `None -> Lwt_result.return { q with chosen = [] }
         | `All ->
             Lwt_result.map
               (fun (v : Core.Admin.Households.listing) ->
                 {
                   q with
                   chosen =
                     List.map
                       (fun (i : Core.Admin.Households.item) -> i.household.id)
                       v.households.items;
                 })
               (Service.list ctx ~access q.selection q.args))
  @@ Out.redirect listed

let chosen decode ~notice change =
  In.admin @@ fun access ->
  In.form
  @@ pipe
       ~invalid:(fun fields errors ctx ->
         let q =
           Result.value
             (Wire.Household.read fields)
             ~default:Wire.Household.everyone
         in
         Lwt_result.map
           (Page.Admin.Households.list (Entry.invalid fields errors))
           (Service.list ctx ~access q.selection q.args))
       decode
       (fun ctx (q, households, target) ->
         Lwt_result.map (Fun.const q) (change ctx ~access households target))
  @@ Out.redirect ~notice listed

let new_ =
  Out.static (Page.Admin.Households.create (Entry.of_values Wire.User.defaults))

let create =
  In.admin @@ fun access ->
  In.form
  @@ pipe
       ~invalid:(Invalid.page Page.Admin.Households.create)
       Wire.User.decode (Service.create ~access)
  @@ Out.to_route ~notice:(fun l -> l.notice.guest_added) Path.admin_household

let show config =
  In.admin @@ fun access ->
  In.param Path.admin_household @@ fun id ->
  In.query
  @@ pipe
       (fun q ->
         Result.map
           (fun (q : Wire.Household.query) -> q.selection)
           (Wire.Household.read q))
       (fun ctx selection ->
         Lwt_result.map (fun v -> (selection, v)) (Service.get ctx ~access id))
  @@ Out.html (fun (selection, v) -> view config ~selection Viewing v)

let update config =
  In.admin @@ fun access ->
  In.param Path.admin_household @@ fun id ->
  In.form
  @@ pipe
       ~invalid:
         (Invalid.load
            (fun ctx -> Service.get ctx ~access id)
            (fun v s -> view config (Open (Settings, s)) v))
       Wire.Household.decode
       (fun ctx settings -> Service.update ctx ~access id settings)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.saved)
       (Path.link Path.admin_household id)

let delete =
  In.admin @@ fun access ->
  In.param Path.admin_household_delete @@ fun id ->
  In.form
  @@ pipe (fun _ -> Ok id) (Service.delete ~access)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.household_deleted)
       (Path.link Path.admin_households ())
