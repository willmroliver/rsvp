open Port
open Domain
open Lwt_result.Syntax

type available =
  (Event.(id t), Form.(id t), Photo.(id t), Photo.Album.(id t)) Mail.available

type letter = { mail : Mail.((id, Localised.id) t); available : available }

let ids (a : available) : (_, _, _, _) Mail.available =
  {
    events = List.map (fun (e : _ Event.t) -> e.id) a.events;
    forms = List.map (fun (f : _ Form.t) -> f.id) a.forms;
    photos = List.map (fun (p : _ Photo.t) -> p.id) a.photos;
    albums = List.map (fun (b : _ Photo.Album.t) -> b.id) a.albums;
  }

let event (a : available) id =
  List.find_opt (fun (e : _ Event.t) -> e.id = id) a.events

let form (a : available) id =
  List.find_opt (fun (f : _ Form.t) -> f.id = id) a.forms

let photo (a : available) id =
  List.find_opt (fun (p : _ Photo.t) -> p.id = id) a.photos

let album (a : available) id =
  List.find_opt (fun (b : _ Photo.Album.t) -> b.id = id) a.albums

type recipient = {
  user : User.t;
  email : Contact.email;
  link : Auth.(id link);
  replies : Responses.view;
  joined : Event.(id t) list;
}

type grouped = (Photo.Album.(id t) option * Photo.(id t) list) list

type view = {
  letter : letter;
  hooks : (Mail.hook * Mail.id) list;
  grouped : grouped;
}

type sending = {
  mail : Mail.((id, Localised.id) t);
  audience : Mail.audience;
  events : Event.(id t) list;
  forms : Form.(id t) list;
  households : Household.t list;
  unlinked : User.id list;
  received : User.id list;
  selected : User.id list;
}

type addressed = {
  letter : letter;
  recipients : recipient list;
  unaddressed : User.t list;
  unlinked : User.t list;
}

module Make
    (Context : Context)
    (S : sig
      module Mails : Stores.Mails with type db = Context.db
      module Hooks : Stores.Hooks with type db = Context.db
      module Events : Stores.Events with type db = Context.db
      module Forms : Stores.Forms with type db = Context.db
      module Event_users : Stores.Event_users with type db = Context.db
      module Answers : Stores.Answers with type db = Context.db
      module Households : Stores.Households with type db = Context.db
      module Links : Stores.Links with type db = Context.db
      module Mail_users : Stores.Mail_users with type db = Context.db
      module Photos : Stores.Photos with type db = Context.db
      module Albums : Stores.Albums with type db = Context.db
      module Album_photos : Stores.Album_photos with type db = Context.db
    end) =
struct
  open Context
  module Responses = Responses.Make (Context) (S)

  let available ctx : available io =
    let* events = S.Events.list ~db:ctx.db in
    let* forms = S.Forms.list ~db:ctx.db in
    let* photos = S.Photos.all ~db:ctx.db Photo.Everything in
    let+ albums = S.Albums.list ~db:ctx.db in
    { Mail.events; forms; photos; albums }

  let grouped ctx (a : available) : grouped io =
    let* filed = S.Album_photos.of_albums ~db:ctx.db a.albums in
    let+ unfiled = S.Photos.unfiled ~db:ctx.db in
    List.filter_map
      (fun (b, photos) ->
        match photos with [] -> None | _ :: _ -> Some (Some b, photos))
      filed
    @ match unfiled with [] -> [] | _ :: _ -> [ (None, unfiled) ]

  let drafting ctx ~access:(_ : User.admin) =
    let* available = available ctx in
    let+ grouped = grouped ctx available in
    (available, grouped)

  let letter ctx (mail : Mail.((id, Localised.id) t)) =
    let* events = S.Events.of_ids ~db:ctx.db (Mail.events mail.content) in
    let* forms = S.Forms.of_ids ~db:ctx.db (Mail.forms mail.content) in
    let* photos = S.Photos.of_ids ~db:ctx.db (Mail.photos mail.content) in
    let+ albums = S.Albums.of_ids ~db:ctx.db (Mail.albums mail.content) in
    { mail; available = { Mail.events; forms; photos; albums } }

  let of_hook ctx hook =
    let* id = S.Hooks.get ~db:ctx.db hook in
    Lwt_result.bind (S.Mails.get ~db:ctx.db id) (letter ctx)

  let recipient ctx ((user : User.t), email, link) =
    let* replies = Responses.get ctx link in
    let* rows = Responses.of_user ctx user.id in
    Lwt_result.return
      { user; email; link; replies; joined = Event.calendar rows }

  let recipients ctx targets = all (recipient ctx) targets

  let list ctx ~access:(_ : User.admin) =
    let* mails = S.Mails.list ~db:ctx.db in
    let* hooks = S.Hooks.list ~db:ctx.db in
    Lwt_result.return
      (List.map
         (fun (m : (_, _) Mail.t) ->
           ( m,
             List.filter_map
               (fun (hook, id) -> if id = m.id then Some hook else None)
               hooks ))
         mails)

  let get ctx ~access:(_ : User.admin) id =
    let* mail = S.Mails.get ~db:ctx.db id in
    let* available = available ctx in
    let* hooks = S.Hooks.list ~db:ctx.db in
    let+ grouped = grouped ctx available in
    { letter = { mail; available }; hooks; grouped }

  let create ctx ~access:(_ : User.admin)
      (m : Mail.((draft, Localised.id option) t)) =
    S.Mails.insert ~db:ctx.db
      {
        m with
        content =
          Mail.map
            (fun (t : (_, _) Localised.text) -> { t with id = () })
            m.content;
      }

  let update ctx ~access:(_ : User.admin) language id m =
    let* old = S.Mails.get ~db:ctx.db id in
    S.Mails.update ~db:ctx.db (Mail.update language old m)

  let delete ctx ~access:(_ : User.admin) id = S.Mails.delete ~db:ctx.db id

  let hook ctx ~access:(_ : User.admin) hook id =
    S.Hooks.update ~db:ctx.db hook id

  let sending ctx ~access:(_ : User.admin) id audience =
    let db = ctx.db in
    let* mail = S.Mails.get ~db id in
    let* events = S.Events.list ~db in
    let* forms = S.Forms.list ~db in
    let* households = S.Households.all ~db in
    let* unlinked = S.Links.unlinked ~db in
    let* received = S.Mail_users.of_mail ~db id in
    let+ selected = S.Mail_users.unsent ~db id audience in
    { mail; audience; events; forms; households; unlinked; received; selected }

  let address ctx ~access:(_ : User.admin) id selected =
    let db = ctx.db in
    let* letter = Lwt_result.bind (S.Mails.get ~db id) (letter ctx) in
    let* people = S.Links.of_users ~db selected in
    let addressed, unaddressed =
      List.partition_map
        (fun ((u : User.t), link) ->
          match u.profile.email with
          | Some e -> Either.Left (u, e, link)
          | None -> Either.Right u)
        people
    in
    let targets, unlinked =
      List.partition_map
        (fun (u, e, link) ->
          match link with
          | Some l -> Either.Left (u, e, l)
          | None -> Either.Right u)
        addressed
    in
    let* recipients = recipients ctx targets in
    Lwt_result.return { letter; recipients; unaddressed; unlinked }

  let record ctx (letter : letter) (r : recipient) =
    S.Mail_users.insert ~db:ctx.db letter.mail.id r.user.id
end
