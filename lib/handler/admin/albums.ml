open Common
module Service = Core.Albums.Make (Context) (Uploads.Stores)

let list =
  In.admin @@ fun by ->
  In.unit
  @@ pipe Result.ok (Service.list ~by)
  @@ Out.html Page.Admin.Albums.list

let new_ =
  In.admin @@ fun by ->
  In.unit
  @@ pipe Result.ok (Service.choices ~by)
  @@ fun choices -> Out.static (Page.Admin.Albums.create choices Entry.blank)

let create =
  In.admin @@ fun by ->
  In.language @@ fun language ->
  In.form
  @@ pipe
       ~invalid:
         (Invalid.load
            (fun ctx -> Service.choices ctx ~by ())
            Page.Admin.Albums.create)
       (Wire.Photo.Album.decode language)
       (Service.create ~by)
  @@ Out.to_route ~notice:(fun l -> l.notice.album_added) Path.admin_album

let show =
  In.admin @@ fun by ->
  In.param Path.admin_album @@ fun id ->
  In.query
  @@ pipe paged (fun ctx args -> Service.get ctx ~by id args)
  @@ Out.html (Page.Admin.Albums.view Viewing)

let update =
  In.admin @@ fun by ->
  In.param Path.admin_album @@ fun id ->
  In.language @@ fun language ->
  In.form
  @@ pipe
       ~invalid:
         (Invalid.load
            (fun ctx -> Service.get ctx ~by id Encoding.Listing.default)
            (fun v s -> Page.Admin.Albums.view (Open ((), s)) v))
       (Wire.Photo.Album.decode language)
       (fun ctx a -> Service.update ctx ~by language id a)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.saved)
       (Path.link Path.admin_album id)

let delete =
  In.admin @@ fun by ->
  In.param Path.admin_album_delete @@ fun id ->
  In.form
  @@ pipe (fun _ -> Ok id) (Service.delete ~by)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.album_deleted)
       (Path.link Path.admin_albums ())

let add (config : Config.t) =
  In.admin @@ fun by ->
  In.session @@ fun s ->
  In.param Path.admin_album_photos @@ fun id ->
  Uploads.uploads s.user.id @@ fun (uploads, refused) ->
  pipe Result.ok
    (fun ctx uploads ->
      Service.upload ctx ~by ~bucket:config.files ~file:Uploads.file id uploads)
    (Uploads.uploaded (Path.link Path.admin_album id) refused)
    uploads

let chosen =
  In.admin @@ fun by ->
  In.param Path.admin_album_chosen @@ fun id ->
  In.form
  @@ pipe Wire.Photo.chosen_photos (fun ctx photos ->
      Service.add ctx ~by id photos)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.photos_added)
       (Path.link Path.admin_album id)

let choose =
  In.admin @@ fun by ->
  In.param Path.admin_album_choose @@ fun id ->
  In.query
  @@ pipe paged (fun ctx args -> Service.others ctx ~by id args)
  @@ Out.html Page.Admin.Albums.choose
