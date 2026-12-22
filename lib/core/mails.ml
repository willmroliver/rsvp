open Port
open Domain
module Lists = Proof.Lists
open Lwt_result.Syntax

type letter = {
  mail : (Mail.id, Localised.id) Mail.t;
  events : Event.id Event.t list;
  forms : Form.id Form.t list;
  photos : Photo.id Photo.t list;
  albums : Photo.Album.id Photo.Album.t list;
}

type recipient = {
  user : User.id User.t;
  email : Contact.email;
  link : Auth.id Auth.link;
  replies : Responses.view;
  joined : Event.id Event.t list;
}

type view = { letter : letter; hooks : (Mail.hook * Mail.id) list }

type sending = {
  mail : (Mail.id, Localised.id) Mail.t;
  audience : Form.id Mail.audience;
  events : Event.id Event.t list;
  forms : Form.id Form.t list;
  households : Household.t list;
  links : Auth.id Auth.link list;
  received : User.id list;
  chosen : User.id list;
}

type sent = {
  letter : letter;
  recipients : recipient list;
  unaddressed : User.id User.t list;
  unlinked : User.id User.t list;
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
    end) =
struct
  open Context
  module Responses = Responses.Make (Context) (S)

  let available ctx =
    let* events = S.Events.list ~db:ctx.db in
    let* forms = S.Forms.list ~db:ctx.db in
    let* households = S.Households.list ~db:ctx.db in
    let* photos = S.Photos.list ~db:ctx.db in
    let+ albums = S.Albums.list ~db:ctx.db in
    let admins =
      List.filter (fun (u : _ User.t) -> u.admin) (Household.users households)
    in
    ( events,
      forms,
      List.filter_map
        (fun p ->
          List.find_map (fun (u : _ User.t) -> Photo.uploaded_by u.id p) admins)
        photos,
      albums )

  let of_hook ctx hook =
    let* id = S.Hooks.get ~db:ctx.db hook in
    let* mail = S.Mails.get ~db:ctx.db id in
    let+ events, forms, photos, albums = available ctx in
    { mail; events; forms; photos; albums }

  let hooked ctx =
    all
      (fun hook ->
        Lwt_result.map (fun letter -> (hook, letter)) (of_hook ctx hook))
      Mail.hooks

  let recipient ctx ((user : _ User.t), email, link) =
    let* replies = Responses.get ctx link in
    let* rows = Responses.of_user ctx user.id in
    Lwt_result.return
      { user; email; link; replies; joined = Event.calendar rows }

  let recipients ctx targets = all (recipient ctx) targets

  let list ctx =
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

  let get ctx id =
    let* mail = S.Mails.get ~db:ctx.db id in
    let* events, forms, photos, albums = available ctx in
    let* hooks = S.Hooks.list ~db:ctx.db in
    Lwt_result.return
      { letter = { mail; events; forms; photos; albums }; hooks }

  let create ctx (m : (Mail.draft, Localised.id option) Mail.t) =
    S.Mails.insert ~db:ctx.db
      {
        m with
        content =
          Mail.map
            (fun (t : (_, _) Localised.text) -> { t with id = () })
            m.content;
      }

  let update ctx language id m =
    let* old = S.Mails.get ~db:ctx.db id in
    S.Mails.update ~db:ctx.db (Mail.update language old m)

  let delete ctx id = S.Mails.delete ~db:ctx.db id
  let hook ctx hook id = S.Hooks.update ~db:ctx.db hook id

  let users households =
    List.concat_map (fun (h : Household.t) -> Lists.to_list h.users) households

  let sending ctx id audience =
    let db = ctx.db in
    let* mail = S.Mails.get ~db id in
    let* events, forms, _, _ = available ctx in
    let* households = S.Households.list ~db in
    let* links = S.Links.list ~db in
    let* event_users = S.Event_users.list ~db in
    let* received = S.Mail_users.of_mail ~db id in
    let* resolved =
      match audience with
      | Mail.Unanswered f ->
          let* (form : _ Form.t) = S.Forms.get ~db f in
          let+ answers = S.Answers.list ~db form.questions in
          Mail.Unanswered (form, answers)
      | Everyone -> Lwt_result.return Mail.Everyone
      | Invitees e -> Lwt_result.return (Mail.Invitees e)
      | Responded (e, r) -> Lwt_result.return (Mail.Responded (e, r))
      | Unreplied e -> Lwt_result.return (Mail.Unreplied e)
    in
    Lwt_result.return
      {
        mail;
        audience;
        events;
        forms;
        households;
        links;
        received;
        chosen =
          Mail.chosen resolved ~received
            (List.map (fun (u : _ User.t) -> u.id) (users households))
            event_users;
      }

  let send ctx id chosen =
    let db = ctx.db in
    let* mail = S.Mails.get ~db id in
    let* events, forms, photos, albums = available ctx in
    let* households = S.Households.list ~db in
    let* links = S.Links.list ~db in
    let addressed, unaddressed =
      List.partition_map
        (fun (u : _ User.t) ->
          match u.email with
          | Some e -> Either.Left (u, e)
          | None -> Either.Right u)
        (List.filter
           (fun (u : _ User.t) -> List.mem u.id chosen)
           (users households))
    in
    let targets, unlinked =
      List.partition_map
        (fun ((u : _ User.t), e) ->
          match
            List.find_map
              (fun l -> Option.map (fun _ -> l) (Auth.user l u.id))
              links
          with
          | Some l -> Either.Left (u, e, l)
          | None -> Either.Right u)
        addressed
    in
    let* recipients = recipients ctx targets in
    Lwt_result.return
      {
        letter = { mail; events; forms; photos; albums };
        recipients;
        unaddressed;
        unlinked;
      }

  let record ctx (letter : letter) (r : recipient) =
    S.Mail_users.insert ~db:ctx.db letter.mail.id r.user.id
end
