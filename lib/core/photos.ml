open Port
open Domain
open Lwt_result.Syntax
module Album = Photo.Album

type subject =
  ( User.id User.t,
    Household.t,
    Event.id Event.t,
    Album.id Album.t,
    Form.id Form.t )
  Photo.within

let selection : subject -> Photo.selection = function
  | Everything -> Everything
  | Uploaded_by u -> Uploaded_by u.id
  | Household h -> Household h.id
  | During e -> During e.id
  | Album a -> Album a.id
  | Answered f -> Answered f.id

type overview = {
  selection : Photo.selection;
  photos : Photo.id Photo.t Encoding.Listing.page;
  uploads : (Household.t * (User.id User.t * int) list) list;
  events : Event.id Event.t list;
  albums : Album.id Album.t list;
  forms : Form.id Form.t list;
}

type 'within view = {
  within : 'within;
  photo : Photo.id Photo.t;
  uploader : User.id User.t option;
  before : Photo.id Photo.t option;
  after : Photo.id Photo.t option;
}

type filed = {
  subject : subject;
  albums : Album.id Album.t list;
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

  let store ctx ~bucket ~file ((p : Photo.draft Photo.t), content) =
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

  let by users photos =
    List.filter_map
      (fun p ->
        List.find_map (fun (u : _ User.t) -> Photo.uploaded_by u.id p) users)
      photos

  let found make r =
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
        found
          (fun h ->
            Option.fold ~none:Photo.Everything
              ~some:(fun u -> Photo.Uploaded_by u)
              (Household.user h u))
          (S.Households.of_user ~db u)
    | Household h -> found (fun h -> Photo.Household h) (S.Households.get ~db h)
    | During e -> found (fun e -> Photo.During e) (S.Events.get ~db e)
    | Album a -> found (fun a -> Photo.Album a) (S.Albums.get ~db a)
    | Answered f -> found (fun f -> Photo.Answered f) (S.Forms.get ~db f)

  let photos ctx : subject -> _ = function
    | Everything -> S.Photos.list ~db:ctx.db
    | Uploaded_by u -> S.Photos.of_uploader ~db:ctx.db u.id
    | Household h ->
        let+ all = S.Photos.list ~db:ctx.db in
        by (Proof.Lists.to_list h.users) all
    | During e ->
        let+ all = S.Photos.list ~db:ctx.db in
        List.filter_map (Photo.during e.schedule) all
    | Album a ->
        let+ photos = S.Album_photos.of_albums ~db:ctx.db [ a.id ] in
        List.map snd photos
    | Answered f ->
        let* answers = S.Answers.list ~db:ctx.db f.questions in
        S.Photos.of_ids ~db:ctx.db (List.concat_map Form.Answer.photos answers)

  let view ctx within photos (photo : _ Photo.t) =
    let+ uploader = uploader ctx photo in
    let before, after =
      Option.value ~default:(None, None) (Photo.around photos photo.id)
    in
    { within; photo; uploader; before; after }

  let overview ctx selection args =
    let* all = S.Photos.list ~db:ctx.db in
    let* households = S.Households.list ~db:ctx.db in
    let* events = S.Events.list ~db:ctx.db in
    let* albums = S.Albums.list ~db:ctx.db in
    let* forms = S.Forms.list ~db:ctx.db in
    let* subject = resolve ctx selection in
    let+ shown = photos ctx subject in
    {
      selection;
      photos = Encoding.Listing.of_list args (Photo.chronological shown);
      uploads =
        List.filter_map
          (fun (h : Household.t) ->
            match
              List.filter_map
                (fun (u : _ User.t) ->
                  match List.length (by [ u ] all) with
                  | 0 -> None
                  | n -> Some (u, n))
                (Proof.Lists.to_list h.users)
            with
            | [] -> None
            | counts -> Some (h, counts))
          households;
      events;
      albums;
      forms =
        List.filter
          (fun (f : _ Form.t) ->
            List.exists
              (fun (Form.Question.Question q) ->
                match q.kind with
                | Photos -> true
                | One _ | Many _ | Free -> false)
              f.questions)
          forms;
    }

  let get ctx selection id =
    let* photo = S.Photos.get ~db:ctx.db id in
    let* subject = resolve ctx selection in
    let* within = photos ctx subject in
    let* subject, shown =
      match Photo.around within id with
      | Some _ -> Lwt_result.return (subject, within)
      | None ->
          let+ all = S.Photos.list ~db:ctx.db in
          (Photo.Everything, all)
    in
    let* albums = S.Albums.list ~db:ctx.db in
    let* chosen = S.Album_photos.of_photo ~db:ctx.db id in
    view ctx { subject; albums; chosen } (Photo.chronological shown) photo

  let update_albums ctx id albums = S.Album_photos.replace ~db:ctx.db id albums

  let own ?by ctx id =
    let* p = S.Photos.get ~db:ctx.db id in
    match by with
    | None -> Lwt_result.return p
    | Some user ->
        Option.fold
          ~none:(Lwt_result.fail Error.Not_found)
          ~some:Lwt_result.return (Photo.uploaded_by user p)

  let update ?by ctx id caption =
    let* p = own ?by ctx id in
    S.Photos.update ~db:ctx.db { p with caption }

  let delete ?by ctx ~bucket ~file id =
    let* p = own ?by ctx id in
    let* () = S.Photos.delete ~db:ctx.db id in
    let+ () =
      Lwt.map
        (function Error Error.Not_found -> Ok () | r -> r)
        (S.Files.delete ~bucket (fst (file (p.digest, p.format))))
    in
    p
end
