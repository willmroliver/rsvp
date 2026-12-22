open Port
open Domain
open Lwt_result.Syntax
module Album = Photo.Album

type member =
  (User.id User.t, Household.t, Event.id Event.t, Form.id Form.t) Album.member

type choices = {
  households : Household.t list;
  events : Event.id Event.t list;
  forms : Form.id Form.t list;
}

type listed = {
  album : Album.id Album.t;
  photos : Photo.id Photo.t list;
  audience : member list;
}

type edited = {
  album : Album.id Album.t;
  audience : member list;
  photos : Photo.id Photo.t Encoding.Listing.page;
  choices : choices;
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
      module Answers : Stores.Answers with type db = Context.db
      module Files : Files
    end) =
struct
  open Context
  module Photos = Photos.Make (Context) (S)

  let choices ctx () =
    let* households = S.Households.list ~db:ctx.db in
    let* events = S.Events.list ~db:ctx.db in
    let+ forms = S.Forms.list ~db:ctx.db in
    { households; events; forms }

  let member (c : choices) : Album.group -> member option = function
    | User u ->
        Option.map
          (fun x -> Album.User x)
          (List.find_opt
             (fun (x : _ User.t) -> x.id = u)
             (Household.users c.households))
    | Household h ->
        Option.map
          (fun x -> Album.Household x)
          (List.find_opt (fun (x : Household.t) -> x.id = h) c.households)
    | Event e ->
        Option.map
          (fun x -> Album.Event x)
          (List.find_opt (fun (x : _ Event.t) -> x.id = e) c.events)
    | Form f ->
        Option.map
          (fun x -> Album.Form x)
          (List.find_opt (fun (x : _ Form.t) -> x.id = f) c.forms)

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

  let listed choices ((album : _ Album.t), photos) =
    {
      album;
      photos;
      audience = List.filter_map (member choices) (Album.groups album.audience);
    }

  let list ctx () =
    let* albums = S.Albums.list ~db:ctx.db in
    let* choices = choices ctx () in
    let+ shown = with_photos ctx albums in
    List.map (listed choices) shown

  let create ctx album = S.Albums.insert ~db:ctx.db album

  let photos_of ctx (album : _ Album.t) =
    let+ photos = S.Album_photos.of_albums ~db:ctx.db [ album.id ] in
    List.map snd photos

  let get ctx id args =
    let* album = S.Albums.get ~db:ctx.db id in
    let* choices = choices ctx () in
    let+ photos = photos_of ctx album in
    {
      album;
      audience = (listed choices (album, photos)).audience;
      photos = Encoding.Listing.of_list args photos;
      choices;
    }

  let others ctx id args =
    let* album = S.Albums.get ~db:ctx.db id in
    let+ others = S.Photos.outside ~db:ctx.db id in
    (album, Encoding.Listing.of_list args others)

  let update ctx language id album =
    let* old = S.Albums.get ~db:ctx.db id in
    S.Albums.update ~db:ctx.db (Album.update language old album)

  let delete ctx id = S.Albums.delete ~db:ctx.db id
  let add ctx id photos = S.Album_photos.insert ~db:ctx.db id photos

  let add_selection ctx id selection =
    let* subject = Photos.resolve ctx selection in
    let* photos = Photos.photos ctx subject in
    add ctx id (List.map (fun (p : _ Photo.t) -> p.id) photos)

  let upload ctx ~bucket ~file id uploads =
    let* ids = Photos.create ctx ~bucket ~file uploads in
    let+ () = add ctx id ids in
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

  let view ctx person id args =
    let* album = S.Albums.get ~db:ctx.db id in
    match Album.reaches person album with
    | Some album ->
        let+ photos = photos_of ctx album in
        (album, Encoding.Listing.of_list args photos)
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
    | Some a, _ ->
        let* photos = photos_of ctx a in
        Photos.view ctx (Some a) photos p
    | None, Some p -> Photos.view ctx None [] p
end
