open Common
module Service = Core.Albums.Make (Context) (Uploads.Stores)

let person ctx (s : session) = Service.person ctx s.link s.user.id

let list =
  In.session @@ fun s ->
  In.unit
  @@ pipe Result.ok (fun ctx () ->
      Lwt_result.bind (person ctx s) (fun groups ->
          Service.visible ctx groups ()))
  @@ Out.html Page.Albums.list

let show =
  In.session @@ fun s ->
  In.param Path.album_view
  @@ pipe Result.ok (fun ctx id ->
      Lwt_result.bind (person ctx s) (fun groups -> Service.view ctx groups id))
  @@ Out.html Page.Albums.view

let add (config : Config.t) =
  In.session @@ fun s ->
  In.param Path.album_photos @@ fun id ->
  Uploads.uploads s.user.id @@ fun (uploads, refused) ->
  pipe Result.ok
    (fun ctx uploads ->
      Lwt_result.bind (person ctx s) (fun groups ->
          Service.share ctx ~bucket:config.files ~file:Uploads.file groups id
            uploads))
    (Uploads.uploaded (Path.link Path.album_view id) refused)
    uploads
