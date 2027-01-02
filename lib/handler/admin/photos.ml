open Common
module Service = Core.Photos.Make (Context) (Uploads.Stores)

let list =
  In.admin @@ fun access ->
  In.query
  @@ pipe
       (fun q ->
         Result.map (fun args -> (Wire.Photo.selection q, args)) (paged q))
       (fun ctx (selection, args) ->
         Service.overview ctx ~access selection args)
  @@ Out.html Page.Admin.Photos.list

let create (config : Config.t) =
  In.admin @@ fun access ->
  Uploads.uploads (access :> Domain.User.id) @@ fun (uploads, refused) ->
  pipe Result.ok
    (fun ctx uploads ->
      Service.create ctx ~bucket:config.files ~file:Uploads.file uploads)
    (Uploads.uploaded (Path.link Path.admin_photos ()) refused)
    uploads

let with_selection query path =
  Page.Part.Photo.with_selection (Wire.Photo.selection query) path

module Users = Core.Admin.Photo_users.Make (Context) (Uploads.Stores)

let load ctx ~access query id =
  let open Lwt_result.Syntax in
  let search =
    Result.value (Wire.Photo.search query) ~default:Wire.Photo.everyone
  in
  let* v = Service.get ctx ~access (Wire.Photo.selection query) id in
  let+ listing = Users.list ctx ~access id search.term search.args in
  (v, listing)

let show =
  In.admin @@ fun access ->
  In.param Path.admin_photo @@ fun id ->
  In.query
  @@ pipe Result.ok (fun ctx query -> load ctx ~access query id)
  @@ Out.html (Page.Admin.Photos.view Viewing)

let apply route change =
  In.admin @@ fun access ->
  In.param route @@ fun id ->
  In.query @@ fun query ->
  In.form
  @@ pipe
       ~invalid:(fun fields errors ctx ->
         Lwt_result.map
           (Page.Admin.Photos.view ~entry:(Entry.invalid fields errors) Viewing)
           (load ctx ~access query id))
       Wire.Photo.selected_users
       (fun ctx users -> change ctx ~access id users)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.saved)
       (Path.with_query
          (Wire.Photo.selection_query (Wire.Photo.selection query)
          @ Wire.Photo.search_query
              (Result.value (Wire.Photo.search query)
                 ~default:Wire.Photo.everyone))
          (Path.link Path.admin_photo id))

let add_users = apply Path.admin_photo_users Users.create
let remove_users = apply Path.admin_photo_users_delete Users.delete

let update =
  In.admin @@ fun access ->
  In.param Path.admin_photo @@ fun id ->
  In.query @@ fun query ->
  In.form
  @@ pipe
       ~invalid:
         (Invalid.load
            (fun ctx -> load ctx ~access query id)
            (fun v s -> Page.Admin.Photos.view (Open ((), s)) v))
       Wire.Photo.decode
       (fun ctx caption ->
         Service.update ~access:(Core.Photos.Admin access) ctx id caption)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.saved)
       (with_selection query (Path.link Path.admin_photo id))

let delete (config : Config.t) =
  In.admin @@ fun access ->
  In.param Path.admin_photo_delete @@ fun id ->
  In.form
  @@ pipe
       (fun _ -> Ok id)
       (fun ctx id ->
         Service.delete ~access:(Core.Photos.Admin access) ctx
           ~bucket:config.files ~file:Uploads.file id)
  @@ fun p req ->
  let%lwt () = Uploads.purge config p in
  Out.to_route
    ~notice:(fun l -> l.notice.photo_deleted)
    Path.admin_photos () req

let update_albums =
  In.admin @@ fun access ->
  In.param Path.admin_photo_albums @@ fun id ->
  In.query @@ fun query ->
  In.form
  @@ pipe Wire.Photo.selected_albums (fun ctx albums ->
      Service.update_albums ctx ~access id albums)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.saved)
       (with_selection query (Path.link Path.admin_photo id))

module Albums = Core.Albums.Make (Context) (Uploads.Stores)

let added =
  In.admin @@ fun access ->
  In.form
  @@ pipe
       (fun fields ->
         Result.map
           (fun album -> (album, Wire.Photo.selection fields))
           (Encoding.Field.one Wire.Photo.Album.id_codec fields
              Wire.Photo.Album.selected))
       (fun ctx (album, selection) ->
         Lwt_result.map
           (fun () -> album)
           (Albums.add_selection ctx ~access album selection))
  @@ Out.redirect
       ~notice:(fun l -> l.notice.photos_added)
       (Path.link Path.admin_album)
