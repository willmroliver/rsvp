open Persistence.Sqlite3
open Common
module Service = Core.Admin.Forms.Make (Context) (Stores)

let list =
  In.admin @@ fun by ->
  In.unit @@ pipe Result.ok (Service.list ~by) @@ Out.html Page.Admin.Forms.list

let show =
  In.admin @@ fun by ->
  In.param Path.admin_form
  @@ pipe Result.ok (Service.get ~by)
  @@ Out.html (Page.Admin.Forms.view Viewing)

let new_ = Out.static (Page.Admin.Forms.create Entry.blank)

let create =
  In.admin @@ fun by ->
  In.language @@ fun language ->
  In.form
  @@ pipe
       ~invalid:(Invalid.page Page.Admin.Forms.create)
       (Wire.Form.decode language Alone)
       (Service.create ~by)
  @@ Out.to_route ~notice:(fun l -> l.notice.form_added) Path.admin_form

let create_for_event =
  In.admin @@ fun by ->
  In.param Path.admin_event_forms @@ fun id ->
  In.language @@ fun language ->
  In.form
  @@ pipe
       ~invalid:
         (Invalid.load
            (fun ctx -> Events.Service.get ctx ~by id)
            (fun v s -> Page.Admin.Events.view (Open (Adding, s)) v))
       (Wire.Form.decode language (Event id))
       (Service.create ~by)
  @@ Out.to_route ~notice:(fun l -> l.notice.form_added) Path.admin_form

let update =
  In.admin @@ fun by ->
  In.param Path.admin_form @@ fun id ->
  In.language @@ fun language ->
  In.form
  @@ pipe
       ~invalid:
         (Invalid.load
            (fun ctx -> Service.get ctx ~by id)
            (fun v s -> Page.Admin.Forms.view (Open (Renaming, s)) v))
       Wire.Form.title
       (fun ctx title -> Service.update ctx ~by language id title)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.saved)
       (Path.link Path.admin_form id)

let delete =
  In.admin @@ fun by ->
  In.param Path.admin_form_delete @@ fun id ->
  In.form
  @@ pipe (fun _ -> Ok id) (Service.delete ~by)
  @@ Out.redirect
       ~notice:(fun l -> l.notice.form_deleted)
       (Option.fold
          ~none:(Path.link Path.admin_forms ())
          ~some:(Path.link Path.admin_event))
