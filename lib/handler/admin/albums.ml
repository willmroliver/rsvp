open Common
module Service = Core.Albums.Make (Context) (Uploads.Stores)

let list =
  In.unit @@ pipe Result.ok Service.list @@ Out.html Page.Admin.Albums.list

let new_ =
  In.unit
  @@ pipe Result.ok Service.choices
  @@ fun choices -> Out.static (Page.Admin.Albums.create choices Entry.blank)

let create =
  In.language @@ fun language ->
  In.form
  @@ pipe
       ~invalid:
         (Invalid.load
            (fun ctx -> Service.choices ctx ())
            Page.Admin.Albums.create)
       (Wire.Photo.Album.decode language)
       Service.create
  @@ Out.to_route ~notice:(fun l -> l.notice.album_added) Path.admin_album

let show =
  In.param Path.admin_album @@ fun id ->
  In.query
  @@ pipe paged (fun ctx args -> Service.get ctx id args)
  @@ Out.html (Page.Admin.Albums.view Viewing)

let update =
  In.param Path.admin_album @@ fun id ->
  In.language @@ fun language ->
  In.form
  @@ pipe
       ~invalid:
         (Invalid.load
            (fun ctx -> Service.get ctx id Encoding.Listing.default)
            (fun v s -> Page.Admin.Albums.view (Open ((), s)) v))
       (Wire.Photo.Album.decode language)
       (fun ctx a -> Service.update ctx language id a)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.saved)
       (Path.link Path.admin_album id)

let delete =
  In.param Path.admin_album_delete @@ fun id ->
  In.form
  @@ pipe (fun _ -> Ok id) Service.delete
  @@ Out.to_path
       ~notice:(fun l -> l.notice.album_deleted)
       (Path.link Path.admin_albums ())

let add (config : Config.t) =
  In.session @@ fun s ->
  In.param Path.admin_album_photos @@ fun id ->
  Uploads.uploads s.user.id @@ fun (uploads, refused) ->
  pipe Result.ok
    (fun ctx uploads ->
      Service.upload ctx ~bucket:config.files ~file:Uploads.file id uploads)
    (Uploads.uploaded (Path.link Path.admin_album id) refused)
    uploads

let chosen =
  In.param Path.admin_album_chosen @@ fun id ->
  In.form
  @@ pipe Wire.Photo.chosen_photos (fun ctx photos -> Service.add ctx id photos)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.photos_added)
       (Path.link Path.admin_album id)

let choose =
  In.param Path.admin_album_choose @@ fun id ->
  In.query
  @@ pipe paged (fun ctx args -> Service.others ctx id args)
  @@ Out.html Page.Admin.Albums.choose
