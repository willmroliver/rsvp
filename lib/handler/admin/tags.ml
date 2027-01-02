open Persistence.Sqlite3
open Common
module Service = Core.Admin.Tags.Make (Context) (Stores)

let list =
  In.admin @@ fun by ->
  In.unit
  @@ pipe Result.ok (Service.list ~by)
  @@ Out.html (Page.Admin.Tags.list Viewing)

let back = Path.link Path.admin_tags ()

let create =
  In.admin @@ fun by ->
  In.form
  @@ pipe
       ~invalid:
         (Invalid.load
            (fun ctx -> Service.list ctx ~by ())
            (fun v s -> Page.Admin.Tags.list (Open (New, s)) v))
       Wire.Tag.decode (Service.create ~by)
  @@ Out.to_path ~notice:(fun l -> l.notice.tag_added) back

let update =
  In.admin @@ fun by ->
  In.param Path.admin_tag @@ fun id ->
  In.form
  @@ pipe
       ~invalid:
         (Invalid.load
            (fun ctx -> Service.list ctx ~by ())
            (fun v s -> Page.Admin.Tags.list (Open (Tag id, s)) v))
       Wire.Tag.decode
       (fun ctx tag -> Service.update ctx ~by id tag)
  @@ Out.to_path ~notice:(fun l -> l.notice.saved) back

let delete =
  In.admin @@ fun by ->
  In.param Path.admin_tag_delete @@ fun id ->
  In.form
  @@ pipe (fun _ -> Ok id) (Service.delete ~by)
  @@ Out.to_path ~notice:(fun l -> l.notice.tag_deleted) back
