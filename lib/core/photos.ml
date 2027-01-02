open Port
open Domain
open Lwt_result.Syntax
module Album = Photo.Album

type subject =
  (User.t, Household.t, Event.(id t), Album.(id t), Form.(id t)) Photo.within

let selection : subject -> Photo.selection = function
  | Everything -> Everything
  | Uploaded_by u -> Uploaded_by u.id
  | Household h -> Household h.id
  | During e -> During e.id
  | Album a -> Album a.id
  | Answered f -> Answered f.id
  | Users u -> Users u.id

type overview = {
  selection : Photo.selection;
  photos : Photo.(id t) Encoding.Listing.page;
  uploads : (Household.t * (User.t * int) Proof.Lists.non_empty) list;
  events : Event.(id t) list;
  albums : Album.(id t) list;
  forms : Form.(id t) list;
}

type 'within view = {
  within : 'within;
  photo : Photo.(id t);
  uploader : User.t option;
  before : Photo.(id t) option;
  after : Photo.(id t) option;
}

type access = Admin of User.admin | Uploader of User.id

type filed = {
  subject : subject;
  albums : Album.(id t) list;
  chosen : Album.id list;
}

module Make
    (Context : Context)
    (S : sig
      module Photos : Stores.Photos with type db = Context.db
      module Households : Stores.Households with type db = Context.db
      module Events : Stores.Events with type db = Context.db
      module Albums : Stores.Albums with type db = Context.db
      module Album_photos : Stores.Album_photos with type db = Context.db
      module Forms : Stores.Forms with type db = Context.db
      module Answers : Stores.Answers with type db = Context.db
      module Files : Files
    end) =
struct
  open Context

  let store ctx ~bucket ~file ((p : Photo.(draft t)), content) =
    let* existing = S.Photos.of_digest ~db:ctx.db p.digest in
    match existing with
    | Some found -> Lwt_result.return found.id
    | None ->
        let key, kind = file (p.digest, p.format) in
        let* () = S.Files.put ~bucket ~kind key content in
        S.Photos.insert ~db:ctx.db p

  let create ctx ~bucket ~file uploads = all (store ctx ~bucket ~file) uploads

  let uploader ctx (p : _ Photo.t) =
    match p.uploader with
    | Some u ->
        let+ h = S.Households.of_user ~db:ctx.db u in
        Household.user h u
    | None -> Lwt_result.return None

  let or_everything make r =
    Lwt.map
      (function
        | Ok v -> Ok (make v)
        | Error Error.Not_found -> Ok Photo.Everything
        | Error e -> Error e)
      r

  let resolve ctx : Photo.selection -> subject io =
    let db = ctx.db in
    function
    | Everything -> Lwt_result.return Photo.Everything
    | Uploaded_by u ->
        or_everything
          (fun h ->
            Option.fold ~none:Photo.Everything
              ~some:(fun u -> Photo.Uploaded_by u)
              (Household.user h u))
          (S.Households.of_user ~db u)
    | Household h ->
        or_everything (fun h -> Photo.Household h) (S.Households.get ~db h)
    | During e -> or_everything (fun e -> Photo.During e) (S.Events.get ~db e)
    | Album a -> or_everything (fun a -> Photo.Album a) (S.Albums.get ~db a)
    | Answered f ->
        or_everything (fun f -> Photo.Answered f) (S.Forms.get ~db f)
    | Users u ->
        or_everything
          (fun h ->
            Option.fold ~none:Photo.Everything
              ~some:(fun u -> Photo.Users u)
              (Household.user h u))
          (S.Households.of_user ~db u)

  let view ctx within (before, after) (photo : _ Photo.t) =
    let+ uploader = uploader ctx photo in
    { within; photo; uploader; before; after }

  let overview ctx ~access:(_ : User.admin) selection args =
    let* uploads = S.Photos.uploads ~db:ctx.db in
    let* events = S.Events.list ~db:ctx.db in
    let* albums = S.Albums.list ~db:ctx.db in
    let* forms = S.Forms.with_photos ~db:ctx.db in
    let* subject = resolve ctx selection in
    let+ photos = S.Photos.list ~db:ctx.db subject args in
    { selection; photos; uploads; events; albums; forms }

  let get ctx ~access:(_ : User.admin) selection id =
    let* photo = S.Photos.get ~db:ctx.db id in
    let* subject = resolve ctx selection in
    let* found = S.Photos.around ~db:ctx.db subject id in
    let* subject, neighbours =
      match found with
      | Some neighbours -> Lwt_result.return (subject, neighbours)
      | None ->
          let+ all = S.Photos.around ~db:ctx.db Photo.Everything id in
          (Photo.Everything, Option.value ~default:(None, None) all)
    in
    let* albums = S.Albums.list ~db:ctx.db in
    let* chosen = S.Album_photos.of_photo ~db:ctx.db id in
    view ctx { subject; albums; chosen } neighbours photo

  let update_albums ctx ~access:(_ : User.admin) id albums =
    S.Album_photos.replace ~db:ctx.db id albums

  let editable ~access ctx id =
    let* p = S.Photos.get ~db:ctx.db id in
    match access with
    | Admin _ -> Lwt_result.return p
    | Uploader user ->
        if Photo.uploaded_by user p then Lwt_result.return p
        else Lwt_result.fail Error.Not_found

  let update ~access ctx id caption =
    let* p = editable ~access ctx id in
    S.Photos.update ~db:ctx.db { p with caption }

  let remove ctx ~bucket ~file (p : Photo.(id t)) =
    let* () = S.Photos.delete ~db:ctx.db p.id in
    let+ () =
      Lwt.map
        (function Error Error.Not_found -> Ok () | r -> r)
        (S.Files.delete ~bucket (fst (file (p.digest, p.format))))
    in
    p

  let delete ~access ctx ~bucket ~file id =
    let* p = editable ~access ctx id in
    remove ctx ~bucket ~file p
end
