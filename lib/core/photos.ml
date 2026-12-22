open Port
open Domain
open Lwt_result.Syntax

type overview = {
  selection : Photo.selection;
  photos : Photo.id Photo.t list;
  uploads : (Household.t * (User.id User.t * int) list) list;
  events : Event.id Event.t list;
  albums : Photo.Album.id Photo.Album.t list;
}

type shown = {
  overview : overview;
  photo : Photo.id Photo.t;
  uploader : User.id User.t option;
  before : Photo.id Photo.t option;
  after : Photo.id Photo.t option;
  chosen : Photo.Album.id list;
}

module Make
    (Context : Context)
    (S : sig
      module Photos : Stores.Photos with type db = Context.db
      module Households : Stores.Households with type db = Context.db
      module Events : Stores.Events with type db = Context.db
      module Albums : Stores.Albums with type db = Context.db
      module Album_photos : Stores.Album_photos with type db = Context.db
      module Files : Files
    end) =
struct
  open Context

  let store ctx ~bucket ~file ((p : Photo.draft Photo.t), content) =
    let* existing = S.Photos.of_digest ~db:ctx.db p.digest in
    match existing with
    | Some found -> Lwt_result.return found.id
    | None ->
        let key, kind = file p in
        let* () = S.Files.put ~bucket ~kind key content in
        S.Photos.insert ~db:ctx.db p

  let create ctx ~bucket ~file uploads = all (store ctx ~bucket ~file) uploads
  let list ctx () = S.Photos.list ~db:ctx.db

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

  let selected ctx all events = function
    | Photo.Everything -> Lwt_result.return all
    | Uploaded_by u ->
        Lwt_result.return (List.filter_map (Photo.uploaded_by u) all)
    | Household h ->
        let+ h = S.Households.get ~db:ctx.db h in
        by (Proof.Lists.to_list h.users) all
    | During e ->
        Lwt_result.return
          (Option.fold ~none:[]
             ~some:(fun (ev : _ Event.t) ->
               List.filter_map (Photo.during ev.schedule) all)
             (List.find_opt (fun (ev : _ Event.t) -> ev.id = e) events))
    | Album a ->
        let+ photos = S.Album_photos.of_albums ~db:ctx.db [ a ] in
        List.map snd photos

  let overview ctx selection =
    let* all = S.Photos.list ~db:ctx.db in
    let* households = S.Households.list ~db:ctx.db in
    let* events = S.Events.list ~db:ctx.db in
    let* albums = S.Albums.list ~db:ctx.db in
    let+ photos = selected ctx all events selection in
    {
      selection;
      photos = Photo.chronological photos;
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
    }

  let get ctx selection id =
    let* photo = S.Photos.get ~db:ctx.db id in
    let* within = overview ctx selection in
    let* overview =
      match Photo.around within.photos id with
      | Some _ -> Lwt_result.return within
      | None -> overview ctx Everything
    in
    let before, after =
      Option.fold ~none:(None, None)
        ~some:(fun (before, _, after) -> (before, after))
        (Photo.around overview.photos id)
    in
    let* uploader = uploader ctx photo in
    let+ chosen = S.Album_photos.of_photo ~db:ctx.db id in
    { overview; photo; uploader; before; after; chosen }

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
    let+ () = S.Files.delete ~bucket (fst (file p)) in
    p
end
