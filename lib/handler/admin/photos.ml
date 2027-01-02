open Common
module Service = Core.Photos.Make (Context) (Uploads.Stores)

let list =
  In.admin @@ fun by ->
  In.query
  @@ pipe
       (fun q ->
         Result.map (fun args -> (Wire.Photo.selection q, args)) (paged q))
       (fun ctx (selection, args) -> Service.overview ctx ~by selection args)
  @@ Out.html Page.Admin.Photos.list

let create (config : Config.t) =
  In.admin @@ fun by ->
  Uploads.uploads (by :> Domain.User.id) @@ fun (uploads, refused) ->
  pipe Result.ok
    (fun ctx uploads ->
      Service.create ctx ~bucket:config.files ~file:Uploads.file uploads)
    (Uploads.uploaded (Path.link Path.admin_photos ()) refused)
    uploads

let within query path = Page.Part.Photo.within (Wire.Photo.selection query) path

module Users = Core.Admin.Photo_users.Make (Context) (Uploads.Stores)

let viewed ctx ~by query id =
  let open Lwt_result.Syntax in
  let search =
    Result.value (Wire.Photo.search query) ~default:Wire.Photo.everyone
  in
  let* v = Service.get ctx ~by (Wire.Photo.selection query) id in
  let+ listing = Users.page ctx ~by id search.term search.args in
  (v, listing)

let show =
  In.admin @@ fun by ->
  In.param Path.admin_photo @@ fun id ->
  In.query
  @@ pipe Result.ok (fun ctx query -> viewed ctx ~by query id)
  @@ Out.html (Page.Admin.Photos.view Viewing)

let chosen route change =
  In.admin @@ fun by ->
  In.param route @@ fun id ->
  In.query @@ fun query ->
  In.form
  @@ pipe
       ~invalid:(fun fields errors ctx ->
         Lwt_result.map
           (Page.Admin.Photos.view ~entry:(Entry.invalid fields errors) Viewing)
           (viewed ctx ~by query id))
       Wire.Photo.chosen_users
       (fun ctx users -> change ctx ~by id users)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.saved)
       (Path.with_query
          (Wire.Photo.selection_query (Wire.Photo.selection query)
          @ Wire.Photo.search_query
              (Result.value (Wire.Photo.search query)
                 ~default:Wire.Photo.everyone))
          (Path.link Path.admin_photo id))

let add_users = chosen Path.admin_photo_users Users.create
let remove_users = chosen Path.admin_photo_users_delete Users.delete

let update =
  In.admin @@ fun by ->
  In.param Path.admin_photo @@ fun id ->
  In.query @@ fun query ->
  In.form
  @@ pipe
       ~invalid:
         (Invalid.load
            (fun ctx -> viewed ctx ~by query id)
            (fun v s -> Page.Admin.Photos.view (Open ((), s)) v))
       Wire.Photo.decode
       (fun ctx caption ->
         Service.update ~by:(Core.Photos.Admin by) ctx id caption)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.saved)
       (within query (Path.link Path.admin_photo id))

let delete (config : Config.t) =
  In.admin @@ fun by ->
  In.param Path.admin_photo_delete @@ fun id ->
  In.form
  @@ pipe
       (fun _ -> Ok id)
       (fun ctx id ->
         Service.delete ~by:(Core.Photos.Admin by) ctx ~bucket:config.files
           ~file:Uploads.file id)
  @@ fun p req ->
  let%lwt () = Uploads.purge config p in
  Out.to_route
    ~notice:(fun l -> l.notice.photo_deleted)
    Path.admin_photos () req

let albums =
  In.admin @@ fun by ->
  In.param Path.admin_photo_albums @@ fun id ->
  In.query @@ fun query ->
  In.form
  @@ pipe Wire.Photo.chosen_albums (fun ctx albums ->
      Service.update_albums ctx ~by id albums)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.saved)
       (within query (Path.link Path.admin_photo id))

module Albums = Core.Albums.Make (Context) (Uploads.Stores)

let added =
  In.admin @@ fun by ->
  In.form
  @@ pipe
       (fun fields ->
         Result.map
           (fun album -> (album, Wire.Photo.selection fields))
           (Encoding.Field.one Wire.Photo.Album.id_codec fields
              Wire.Photo.Album.within))
       (fun ctx (album, selection) ->
         Lwt_result.map
           (fun () -> album)
           (Albums.add_selection ctx ~by album selection))
  @@ Out.redirect
       ~notice:(fun l -> l.notice.photos_added)
       (Path.link Path.admin_album)
