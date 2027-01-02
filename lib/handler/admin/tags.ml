open Persistence.Sqlite3
open Common
module Service = Core.Admin.Tags.Make (Context) (Stores)

let list =
  In.admin @@ fun access ->
  In.unit
  @@ pipe Result.ok (Service.list ~access)
  @@ Out.html (Page.Admin.Tags.list Viewing)

let back = Path.link Path.admin_tags ()

let create =
  In.admin @@ fun access ->
  In.form
  @@ pipe
       ~invalid:
         (Invalid.load
            (fun ctx -> Service.list ctx ~access ())
            (fun v s -> Page.Admin.Tags.list (Open (New, s)) v))
       Wire.Tag.decode (Service.create ~access)
  @@ Out.to_path ~notice:(fun l -> l.notice.tag_added) back

let update =
  In.admin @@ fun access ->
  In.param Path.admin_tag @@ fun id ->
  In.form
  @@ pipe
       ~invalid:
         (Invalid.load
            (fun ctx -> Service.list ctx ~access ())
            (fun v s -> Page.Admin.Tags.list (Open (Tag id, s)) v))
       Wire.Tag.decode
       (fun ctx tag -> Service.update ctx ~access id tag)
  @@ Out.to_path ~notice:(fun l -> l.notice.saved) back

let delete =
  In.admin @@ fun access ->
  In.param Path.admin_tag_delete @@ fun id ->
  In.form
  @@ pipe (fun _ -> Ok id) (Service.delete ~access)
  @@ Out.to_path ~notice:(fun l -> l.notice.tag_deleted) back
