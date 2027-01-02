open Common
module Service = Core.Photos.Make (Context) (Uploads.Stores)

let shown ctx (s : session) ~album id =
  Lwt_result.bind (Albums.person ctx s) (fun groups ->
      Albums.Service.photo ctx groups ~user:s.user.id ~album id)

let show =
  In.session @@ fun s ->
  In.param Path.photo_view @@ fun id ->
  In.query
  @@ pipe Result.ok (fun ctx query ->
      shown ctx s
        ~album:
          (match Wire.Photo.selection query with
          | Album a -> Some a
          | Everything | Uploaded_by _ | Household _ | During _ | Answered _
          | Users _ ->
              None)
        id)
  @@ Out.html (Page.Photos.view Viewing)

let update =
  In.session @@ fun s ->
  In.param Path.photo_view @@ fun id ->
  In.form
  @@ pipe
       ~invalid:
         (Invalid.load
            (fun ctx -> shown ctx s ~album:None id)
            (fun v e -> Page.Photos.view (Open ((), e)) v))
       Wire.Photo.decode
       (fun ctx caption ->
         Service.update ~access:(Core.Photos.Uploader s.user.id) ctx id caption)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.saved)
       (Path.link Path.photo_view id)

let delete (config : Config.t) =
  In.session @@ fun s ->
  In.param Path.photo_delete @@ fun id ->
  In.form
  @@ pipe
       (fun _ -> Ok id)
       (fun ctx id ->
         Service.delete ~access:(Core.Photos.Uploader s.user.id) ctx
           ~bucket:config.files ~file:Uploads.file id)
  @@ fun p req ->
  let%lwt () = Uploads.purge config p in
  Out.to_route ~notice:(fun l -> l.notice.photo_deleted) Path.albums () req
