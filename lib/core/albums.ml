open Port
open Domain
open Lwt_result.Syntax
module Album = Photo.Album

type member = (User.t, Household.t, Event.(id t), Form.(id t)) Album.member

type choices = {
  households : Household.t list;
  events : Event.(id t) list;
  forms : Form.(id t) list;
}

type listed = {
  album : Album.(id t);
  photos : Photo.(id t) list;
  audience : member list;
}

type edited = {
  album : Album.(id t);
  audience : member list;
  photos : Photo.(id t) Encoding.Listing.page;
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

  let choices ctx ~by:(_ : User.admin) () =
    let* households = S.Households.list ~db:ctx.db in
    let* events = S.Events.list ~db:ctx.db in
    let+ forms = S.Forms.list ~db:ctx.db in
    { households; events; forms }

  let member (c : choices) : Album.group -> member option = function
    | User u ->
        Option.map
          (fun x -> Album.User x)
          (List.find_opt
             (fun (x : User.t) -> x.id = u)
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

  let listed choices ((album : _ Album.t), photos) =
    {
      album;
      photos;
      audience = List.filter_map (member choices) (Album.groups album.audience);
    }

  let list ctx ~(by : User.admin) () =
    let* albums = S.Albums.list ~db:ctx.db in
    let* choices = choices ctx ~by () in
    let+ shown = S.Album_photos.of_albums ~db:ctx.db albums in
    List.map (listed choices) shown

  let create ctx ~by:(_ : User.admin) album = S.Albums.insert ~db:ctx.db album

  let photos_of ctx album =
    let+ photos = S.Album_photos.of_albums ~db:ctx.db [ album ] in
    List.concat_map snd photos

  let get ctx ~(by : User.admin) id args =
    let* album = S.Albums.get ~db:ctx.db id in
    let* choices = choices ctx ~by () in
    let+ photos = photos_of ctx album in
    {
      album;
      audience = (listed choices (album, photos)).audience;
      photos = Encoding.Listing.of_list args photos;
      choices;
    }

  let others ctx ~by:(_ : User.admin) id args =
    let* album = S.Albums.get ~db:ctx.db id in
    let+ others = S.Photos.outside ~db:ctx.db id in
    (album, Encoding.Listing.of_list args others)

  let update ctx ~by:(_ : User.admin) language id album =
    let* old = S.Albums.get ~db:ctx.db id in
    S.Albums.update ~db:ctx.db (Album.update language old album)

  let delete ctx ~by:(_ : User.admin) id = S.Albums.delete ~db:ctx.db id

  let add ctx ~by:(_ : User.admin) id photos =
    S.Album_photos.insert ~db:ctx.db id photos

  let add_selection ctx ~(by : User.admin) id selection =
    let* subject = Photos.resolve ctx selection in
    let* photos = Photos.photos ctx subject in
    add ctx ~by id (List.map (fun (p : _ Photo.t) -> p.id) photos)

  let upload ctx ~(by : User.admin) ~bucket ~file id uploads =
    let* ids = Photos.create ctx ~bucket ~file uploads in
    let+ () = add ctx ~by id ids in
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
    List.filter (Album.reaches person) albums

  let visible ctx person () =
    let* albums = reachable ctx person in
    S.Album_photos.of_albums ~db:ctx.db albums

  let view ctx person id args =
    let* album = S.Albums.get ~db:ctx.db id in
    if Album.reaches person album then
      let+ photos = photos_of ctx album in
      (album, Encoding.Listing.of_list args photos)
    else Lwt_result.fail Error.Not_found

  let share ctx ~bucket ~file person id uploads =
    let* album = S.Albums.get ~db:ctx.db id in
    if Album.reaches person album && Album.sharing album then
      let* ids = Photos.create ctx ~bucket ~file uploads in
      let+ () = S.Album_photos.insert ~db:ctx.db album.id ids in
      ids
    else Lwt_result.fail Error.Not_found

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
    | None, false -> Lwt_result.fail Error.Not_found
    | Some a, _ ->
        let* photos = photos_of ctx a in
        Photos.view ctx (Some a) photos p
    | None, true -> Photos.view ctx None [] p
end
