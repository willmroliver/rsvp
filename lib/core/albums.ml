open Port
open Domain
open Lwt_result.Syntax
module Album = Photo.Album

type shown = {
  album : Album.id Album.t option;
  before : Photo.id Photo.t option;
  photo : Photo.id Photo.t;
  after : Photo.id Photo.t option;
  uploader : User.id User.t option;
}

type edited = {
  album : Album.id Album.t;
  photos : Photo.id Photo.t list;
  others : Photo.id Photo.t list;
  choices : choices;
}

and choices = {
  households : Household.t list;
  events : Event.id Event.t list;
  forms : Form.id Form.t list;
}

module Make
    (Context : Context)
    (S : sig
      module Albums : Stores.Albums with type db = Context.db
      module Album_photos : Stores.Album_photos with type db = Context.db
      module Photos : Stores.Photos with type db = Context.db
      module Households : Stores.Households with type db = Context.db
      module Events : Stores.Events with type db = Context.db
      module Event_users : Stores.Event_users with type db = Context.db
      module Forms : Stores.Forms with type db = Context.db
      module Files : Files
    end) =
struct
  open Context
  module Photos = Photos.Make (Context) (S)

  let with_photos ctx albums =
    let+ photos =
      S.Album_photos.of_albums ~db:ctx.db
        (List.map (fun (a : _ Album.t) -> a.id) albums)
    in
    List.map
      (fun (a : _ Album.t) ->
        ( a,
          List.filter_map
            (fun (k, p) -> if k = a.id then Some p else None)
            photos ))
      albums

  let one ctx album =
    let+ photos = S.Album_photos.of_albums ~db:ctx.db [ album.Album.id ] in
    (album, List.map snd photos)

  let list ctx () =
    let* albums = S.Albums.list ~db:ctx.db in
    with_photos ctx albums

  let choices ctx () =
    let* households = S.Households.list ~db:ctx.db in
    let* events = S.Events.list ~db:ctx.db in
    let+ forms = S.Forms.list ~db:ctx.db in
    { households; events; forms }

  let create ctx album = S.Albums.insert ~db:ctx.db album

  let get ctx id =
    let* album = S.Albums.get ~db:ctx.db id in
    let* album, photos = one ctx album in
    let* all = S.Photos.list ~db:ctx.db in
    let+ choices = choices ctx () in
    {
      album;
      photos;
      others =
        List.filter_map
          (fun (p : _ Photo.t) ->
            match List.find_opt (fun (q : _ Photo.t) -> q.id = p.id) photos with
            | Some _ -> None
            | None -> Some p)
          (Photo.chronological all);
      choices;
    }

  let update ctx language id album =
    let* old = S.Albums.get ~db:ctx.db id in
    S.Albums.update ~db:ctx.db (Album.update language old album)

  let delete ctx id = S.Albums.delete ~db:ctx.db id
  let add ctx id photos = S.Album_photos.insert ~db:ctx.db id photos

  let upload ctx ~bucket ~file id uploads =
    let* ids = Photos.create ctx ~bucket ~file uploads in
    let+ () = S.Album_photos.insert ~db:ctx.db id ids in
    ids

  let person ctx (link : _ Auth.link) user =
    let* event_users = S.Event_users.of_users ~db:ctx.db [ user ] in
    let+ forms = S.Forms.list ~db:ctx.db in
    Album.person ~user ~household:link.household
      ~events:(List.map (fun (r : Event.user) -> r.event.id) event_users)
      ~forms:
        (List.filter_map
           (fun (f : _ Form.t) ->
             match Event.asked f event_users Fun.id [ user ] with
             | [] -> None
             | _ :: _ -> Some f.id)
           forms)

  let reachable ctx person =
    let+ albums = S.Albums.list ~db:ctx.db in
    List.filter_map (Album.reaches person) albums

  let visible ctx person () =
    let* albums = reachable ctx person in
    with_photos ctx albums

  let view ctx person id =
    let* album = S.Albums.get ~db:ctx.db id in
    match Album.reaches person album with
    | Some album -> one ctx album
    | None -> Lwt_result.fail Error.Not_found

  let share ctx ~bucket ~file person id uploads =
    let* album = S.Albums.get ~db:ctx.db id in
    match Option.bind (Album.reaches person album) Album.sharing with
    | Some album -> upload ctx ~bucket ~file album.id uploads
    | None -> Lwt_result.fail Error.Not_found

  let photo ctx person ~user ~album id =
    let* p = S.Photos.get ~db:ctx.db id in
    let* containing = S.Album_photos.of_photo ~db:ctx.db id in
    let* reachable = reachable ctx person in
    let among =
      List.filter_map
        (fun (a : _ Album.t) ->
          if List.mem a.id containing then Some a else None)
        reachable
    in
    let chosen =
      match List.find_opt (fun (a : _ Album.t) -> Some a.id = album) among with
      | Some a -> Some a
      | None -> List.nth_opt among 0
    in
    match (chosen, Photo.uploaded_by user p) with
    | None, None -> Lwt_result.fail Error.Not_found
    | Some a, _ -> (
        let* _, photos = one ctx a in
        let+ uploader = Photos.uploader ctx p in
        match Photo.around photos id with
        | Some (before, photo, after) ->
            { album = Some a; before; photo; after; uploader }
        | None ->
            { album = Some a; before = None; photo = p; after = None; uploader }
        )
    | None, Some p ->
        let+ uploader = Photos.uploader ctx p in
        { album = None; before = None; photo = p; after = None; uploader }
end
