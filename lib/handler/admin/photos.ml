open Common
module Service = Core.Photos.Make (Context) (Uploads.Stores)

let list =
  In.unit @@ pipe Result.ok Service.list @@ Out.html Page.Admin.Photos.list

let create (config : Config.t) =
  In.session @@ fun s ->
  Uploads.uploads s.user.id @@ fun (uploads, refused) ->
  pipe Result.ok
    (fun ctx uploads ->
      Service.create ctx ~bucket:config.files ~file:Uploads.file uploads)
    (Uploads.uploaded (Path.link Path.admin_photos ()) refused)
    uploads

let show =
  In.param Path.admin_photo @@ pipe Result.ok Service.get
  @@ Out.html (Page.Admin.Photos.view Viewing)

let update =
  In.param Path.admin_photo @@ fun id ->
  In.form
  @@ pipe
       ~invalid:
         (Invalid.load
            (fun ctx -> Service.get ctx id)
            (fun v s -> Page.Admin.Photos.view (Open ((), s)) v))
       Wire.Photo.decode
       (fun ctx caption -> Service.update ctx id caption)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.saved)
       (Path.link Path.admin_photo id)

let delete (config : Config.t) =
  In.param Path.admin_photo_delete @@ fun id ->
  In.form
  @@ pipe
       (fun _ -> Ok id)
       (fun ctx id ->
         Service.delete ctx ~bucket:config.files ~file:Uploads.file id)
  @@ fun p req ->
  let%lwt () = Uploads.purge config p in
  Out.to_route
    ~notice:(fun l -> l.notice.photo_deleted)
    Path.admin_photos () req
