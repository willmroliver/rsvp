open Persistence.Sqlite3
open Common
module Service = Core.Admin.Events.Make (Context) (Stores)

let list =
  In.admin @@ fun access ->
  In.unit
  @@ pipe Result.ok (Service.list ~access)
  @@ Out.html Page.Admin.Events.list

let new_ = Out.static (Page.Admin.Events.create Entry.blank)

let create =
  In.admin @@ fun access ->
  In.language @@ fun language ->
  In.form
  @@ pipe
       ~invalid:(Invalid.page Page.Admin.Events.create)
       (Wire.Event.decode language)
       (Service.create ~access)
  @@ Out.to_route ~notice:(fun l -> l.notice.event_added) Path.admin_event

let show =
  In.admin @@ fun access ->
  In.param Path.admin_event
  @@ pipe Result.ok (Service.get ~access)
  @@ Out.html (Page.Admin.Events.view Viewing)

let update =
  In.admin @@ fun access ->
  In.param Path.admin_event @@ fun id ->
  In.language @@ fun language ->
  In.form
  @@ pipe
       ~invalid:
         (Invalid.load
            (fun ctx -> Service.get ctx ~access id)
            (fun v s -> Page.Admin.Events.view (Open (Editing, s)) v))
       (Wire.Event.decode language)
       (fun ctx e -> Service.update ctx ~access language id e)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.saved)
       (Path.link Path.admin_event id)

let delete =
  In.admin @@ fun access ->
  In.param Path.admin_event_delete @@ fun id ->
  In.form
  @@ pipe (fun _ -> Ok id) (Service.delete ~access)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.event_deleted)
       (Path.link Path.admin_events ())
