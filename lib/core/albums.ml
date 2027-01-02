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
  photos : Photo.(id t) Encoding.Listing.page;
  audience : member list;
}

let cover : Encoding.Listing.args =
  { off = Encoding.Listing.Offset.min; lim = Encoding.Listing.Limit.min }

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

  let choices ctx ~access:(_ : User.admin) () =
    let* households = S.Households.all ~db:ctx.db in
    let* events = S.Events.list ~db:ctx.db in
    let+ forms = S.Forms.list ~db:ctx.db in
    { households; events; forms }

  let member (c : choices) : Album.key -> member option = function
    | Guest u ->
        Option.map
          (fun x -> Album.Guest x)
          (List.find_opt
             (fun (x : User.t) -> x.id = u)
             (Household.users c.households))
    | Household h ->
        Option.map
          (fun x -> Album.Household x)
          (List.find_opt (fun (x : Household.t) -> x.id = h) c.households)
    | Invitees e ->
        Option.map
          (fun x -> Album.Invitees x)
          (List.find_opt (fun (x : _ Event.t) -> x.id = e) c.events)
    | Asked f ->
        Option.map
          (fun x -> Album.Asked x)
          (List.find_opt (fun (x : _ Form.t) -> x.id = f) c.forms)

  let members choices (album : _ Album.t) =
    match album.audience with
    | Everyone -> []
    | Only keys -> List.filter_map (member choices) (Proof.Lists.to_list keys)

  let listed choices (album, photos) =
    { album; photos; audience = members choices album }

  let list ctx ~(access : User.admin) () =
    let* albums = S.Albums.list ~db:ctx.db in
    let* choices = choices ctx ~access () in
    let+ shown = S.Album_photos.list ~db:ctx.db albums cover in
    List.map (listed choices) shown

  let create ctx ~access:(_ : User.admin) album =
    S.Albums.insert ~db:ctx.db album

  let get ctx ~(access : User.admin) id args =
    let* album = S.Albums.get ~db:ctx.db id in
    let* choices = choices ctx ~access () in
    let+ photos = S.Photos.list ~db:ctx.db (Photo.Album album) args in
    { album; audience = members choices album; photos; choices }

  let others ctx ~access:(_ : User.admin) id args =
    let* album = S.Albums.get ~db:ctx.db id in
    let+ others = S.Photos.outside ~db:ctx.db id args in
    (album, others)

  let update ctx ~access:(_ : User.admin) language id album =
    let* old = S.Albums.get ~db:ctx.db id in
    S.Albums.update ~db:ctx.db (Album.update language old album)

  let delete ctx ~access:(_ : User.admin) id = S.Albums.delete ~db:ctx.db id

  let add ctx ~access:(_ : User.admin) id photos =
    S.Album_photos.insert ~db:ctx.db id photos

  let add_selection ctx ~(access : User.admin) id selection =
    let* subject = Photos.resolve ctx selection in
    let* photos = S.Photos.within ~db:ctx.db subject in
    add ctx ~access id (List.map (fun (p : _ Photo.t) -> p.id) photos)

  let upload ctx ~(access : User.admin) ~bucket ~file id uploads =
    let* ids = Photos.create ctx ~bucket ~file uploads in
    let+ () = add ctx ~access id ids in
    ids

  let person ctx (link : _ Auth.link) user =
    let* event_users = S.Event_users.of_users ~db:ctx.db [ user ] in
    let+ forms = S.Forms.asking ~db:ctx.db user in
    Album.person ~user ~household:link.household
      ~events:(List.map (fun (r : Event.user) -> r.event.id) event_users)
      ~forms

  let visible ctx person () =
    let* albums = S.Albums.of_person ~db:ctx.db person in
    S.Album_photos.list ~db:ctx.db albums cover

  let view ctx person id args =
    let* album = S.Albums.get ~db:ctx.db id in
    match Album.reach person album with
    | Viewing | Sharing ->
        let+ photos = S.Photos.list ~db:ctx.db (Photo.Album album) args in
        (album, photos)
    | Hidden -> Lwt_result.fail Error.Not_found

  let share ctx ~bucket ~file person id uploads =
    let* album = S.Albums.get ~db:ctx.db id in
    match Album.reach person album with
    | Sharing ->
        let* ids = Photos.create ctx ~bucket ~file uploads in
        let+ () = S.Album_photos.insert ~db:ctx.db album.id ids in
        ids
    | Hidden | Viewing -> Lwt_result.fail Error.Not_found

  let photo ctx person ~user ~album id =
    let* p = S.Photos.get ~db:ctx.db id in
    let* among = S.Albums.of_person ~db:ctx.db ~photo:id person in
    let chosen =
      match List.find_opt (fun (a : _ Album.t) -> Some a.id = album) among with
      | Some a -> Some a
      | None -> List.nth_opt among 0
    in
    match (chosen, Photo.uploaded_by user p) with
    | None, false -> Lwt_result.fail Error.Not_found
    | Some a, _ ->
        let* neighbours = S.Photos.around ~db:ctx.db (Photo.Album a) p.id in
        Photos.view ctx (Some a)
          (Option.value ~default:(None, None) neighbours)
          p
    | None, true -> Photos.view ctx None (None, None) p
end
