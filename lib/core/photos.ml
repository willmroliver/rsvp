open Port
open Domain
open Lwt_result.Syntax
module Album = Photo.Album

type about =
  | User of User.t
  | Household of Household.t
  | Event of Event.(id t)
  | Album of Album.(id t)
  | Form of Form.(id t)

type overview = {
  filter : Photo.filter;
  photos : Photo.(id t) Encoding.Listing.page;
  uploads : (Household.t * (User.t * int) Proof.Lists.non_empty) list;
  events : Event.(id t) list;
  albums : Album.(id t) list;
  forms : Form.(id t) list;
}

type 'from view = {
  from : 'from;
  photo : Photo.(id t);
  uploader : User.t option;
  before : Photo.(id t) option;
  after : Photo.(id t) option;
}

type access = Admin of User.admin | Uploader of User.id

type filed = {
  filter : Photo.filter;
  about : about option;
  albums : Album.(id t) list;
  selected : Album.id list;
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

  let found r =
    Lwt.map
      (function
        | Ok v -> Ok (Some v)
        | Error Error.Not_found -> Ok None
        | Error e -> Error e)
      r

  let about ctx : Photo.filter -> about option io =
    let db = ctx.db in
    let named make r = Lwt_result.map (Option.map make) (found r) in
    let user u =
      Lwt_result.map
        (fun h ->
          Option.map
            (fun u -> User u)
            (Option.bind h (fun h -> Household.user h u)))
        (found (S.Households.of_user ~db u))
    in
    function
    | Everything -> Lwt_result.return None
    | Uploaded_by u | Users u -> user u
    | Household h -> named (fun h -> Household h) (S.Households.get ~db h)
    | During e -> named (fun e -> Event e) (S.Events.get ~db e)
    | Album a -> named (fun a -> Album a) (S.Albums.get ~db a)
    | Answered f -> named (fun f -> Form f) (S.Forms.get ~db f)

  let view ctx from (before, after) (photo : _ Photo.t) =
    let+ uploader = uploader ctx photo in
    { from; photo; uploader; before; after }

  let overview ctx ~access:(_ : User.admin) filter args =
    let* uploads = S.Photos.uploads ~db:ctx.db in
    let* events = S.Events.list ~db:ctx.db in
    let* albums = S.Albums.list ~db:ctx.db in
    let* forms = S.Forms.with_photos ~db:ctx.db in
    let+ photos = S.Photos.list ~db:ctx.db filter args in
    { filter; photos; uploads; events; albums; forms }

  let get ctx ~access:(_ : User.admin) filter id =
    let* photo = S.Photos.get ~db:ctx.db id in
    let* around = S.Photos.around ~db:ctx.db filter id in
    let* filter, neighbours =
      match around with
      | Some neighbours -> Lwt_result.return (filter, neighbours)
      | None ->
          let+ all = S.Photos.around ~db:ctx.db Photo.Everything id in
          (Photo.Everything, Option.value ~default:(None, None) all)
    in
    let* about = about ctx filter in
    let* albums = S.Albums.list ~db:ctx.db in
    let* selected = S.Album_photos.of_photo ~db:ctx.db id in
    view ctx { filter; about; albums; selected } neighbours photo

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
