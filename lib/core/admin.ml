open Platform.Service
open Port
open Domain
module Lists = Platform.Proof.Lists

let ( let* ) = Lwt_result.bind

type joining = Joined of User.id | Full

type profile = {
  household : Household.t;
  questions : (Form.Question.id, Form.Choice.id) Form.Question.t list;
  users : (User.id User.t * Form.Answer.t list) list;
}

let profile household questions users answers =
  {
    household;
    questions;
    users =
      List.map
        (fun (u : _ User.t) -> (u, Form.Answer.of_user u.id answers))
        users;
  }

type household = {
  profile : profile;
  events : Event.id Event.t list;
  invited : Event.id list;
  links : Auth.id Auth.link list;
}

let invited (event_users : Event.user list) =
  List.sort_uniq compare
    (List.map (fun (r : Event.user) -> r.event.id) event_users)

module Households
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Event_users : Stores.Event_users with type db = Context.db
      module Events : Stores.Events with type db = Context.db
      module Forms : Stores.Forms with type db = Context.db
      module Answers : Stores.Answers with type db = Context.db
      module Links : Stores.Links with type db = Context.db
    end) =
struct
  open Context

  let list ctx args = S.Households.page ~db:ctx.db args
  let create ctx user = S.Households.create ~db:ctx.db user

  let of_user ctx u =
    let* h = S.Households.of_user ~db:ctx.db u in
    Lwt_result.return h.id

  let get ctx id =
    let db = ctx.db in
    let* household = S.Households.get ~db id in
    let users = Lists.to_list household.users in
    let ids = List.map (fun (u : _ User.t) -> u.id) users in
    let* questions = Lwt_result.map Form.questions (S.Forms.profile ~db) in
    let* answers = S.Answers.of_users ~db questions ids in
    let* events = S.Events.list ~db in
    let* event_users = S.Event_users.of_users ~db ids in
    let* links = S.Links.of_household ~db id in
    Lwt_result.return
      {
        profile = profile household questions users answers;
        events;
        invited = invited event_users;
        links;
      }

  let update ctx id settings =
    let* h = S.Households.get ~db:ctx.db id in
    match Household.update h settings with
    | Some h -> S.Households.update ~db:ctx.db h
    | None -> Lwt_result.fail (Error.Conflict "fewer seats than guests")

  let delete ctx id = S.Households.delete ~db:ctx.db id
end

module Invitations
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Event_users : Stores.Event_users with type db = Context.db
    end) =
struct
  open Context

  let update ctx id events =
    let* h = S.Households.get ~db:ctx.db id in
    S.Event_users.replace ~db:ctx.db
      (List.map (fun (u : _ User.t) -> u.id) (Lists.to_list h.users))
      events
end

module Users
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Users : Stores.Users with type db = Context.db
      module Event_users : Stores.Event_users with type db = Context.db
      module Forms : Stores.Forms with type db = Context.db
      module Answers : Stores.Answers with type db = Context.db
    end) =
struct
  open Context

  let questions ctx = Lwt_result.map Form.questions (S.Forms.profile ~db:ctx.db)

  let create ctx id user =
    let* h = S.Households.get ~db:ctx.db id in
    match Household.join h user with
    | Some joining ->
        let* event_users =
          S.Event_users.of_users ~db:ctx.db
            (List.map (fun (u : _ User.t) -> u.id) (Lists.to_list h.users))
        in
        S.Households.join ~db:ctx.db joining (invited event_users)
        |> Lwt_result.map (fun id -> Joined id)
    | None -> Lwt_result.return Full

  let update ctx id ((user : User.draft User.t), answers) =
    let* h = S.Households.of_user ~db:ctx.db id in
    let* () = S.Users.update ~db:ctx.db { user with id } in
    let* () = S.Answers.save_profile ~db:ctx.db id answers in
    Lwt_result.return h.id

  let promote ctx id =
    let* h = S.Households.of_user ~db:ctx.db id in
    let* () = S.Users.promote ~db:ctx.db id in
    Lwt_result.return h.id

  let demote ctx ~by id =
    if by = id then
      Lwt_result.fail (Error.Conflict "an admin cannot remove their own admin")
    else
      let* h = S.Households.of_user ~db:ctx.db id in
      let* () = S.Users.demote ~db:ctx.db id in
      Lwt_result.return h.id

  let delete ctx id =
    let* h = S.Households.of_user ~db:ctx.db id in
    match Household.remove h id with
    | Some Emptied ->
        let* () = S.Households.delete ~db:ctx.db h.id in
        Lwt_result.return None
    | Some (Remains _) ->
        let* () = S.Users.delete ~db:ctx.db id in
        Lwt_result.return (Some h.id)
    | None -> Lwt_result.fail Error.Not_found
end

module Links
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Links : Stores.Links with type db = Context.db
    end) =
struct
  open Context

  let taken =
    Error.Conflict "a link needs people from this household without one"

  let get ctx id = S.Links.get ~db:ctx.db id

  let create ctx id users =
    let* h = S.Households.get ~db:ctx.db id in
    let* links = S.Links.of_household ~db:ctx.db id in
    match Auth.make h ~links users with
    | Some l -> S.Links.insert ~db:ctx.db l
    | None -> Lwt_result.fail taken

  let update ctx id users =
    let* l = S.Links.get ~db:ctx.db id in
    let* h = S.Households.get ~db:ctx.db l.household in
    let* links = S.Links.of_household ~db:ctx.db h.id in
    match Auth.rescope h ~links l users with
    | Some l' ->
        let* () = S.Links.update ~db:ctx.db l' in
        Lwt_result.return h.id
    | None -> Lwt_result.fail taken

  let delete ctx id =
    let* l = S.Links.get ~db:ctx.db id in
    let* () = S.Links.delete ~db:ctx.db id in
    Lwt_result.return l.household
end

module Passkeys
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Passkeys : Stores.Passkeys with type db = Context.db
    end) =
struct
  open Context

  let list ctx user = S.Passkeys.of_user ~db:ctx.db user

  let create ctx verified (p : Passkey.draft Passkey.t) =
    let* passkeys = S.Passkeys.of_user ~db:ctx.db p.user in
    match (passkeys, verified) with
    | [], _ | _, Some _ -> S.Passkeys.insert ~db:ctx.db p
    | _ :: _, None ->
        Lwt_result.fail
          (Error.Conflict "verify with a passkey before adding another")

  let update ctx (p : Passkey.id Passkey.t) =
    let* () = S.Passkeys.update ~db:ctx.db p in
    Lwt_result.return p.id

  let delete ctx ~by id =
    if by = id then
      Lwt_result.fail
        (Error.Conflict "an admin cannot reset their own passkeys")
    else
      let* h = S.Households.of_user ~db:ctx.db id in
      let* () = S.Passkeys.delete ~db:ctx.db id in
      Lwt_result.return h.id
end

module Events
    (Context : Context)
    (S : sig
      module Events : Stores.Events with type db = Context.db
    end) =
struct
  open Context

  let list ctx () = S.Events.list ~db:ctx.db
  let create ctx event = S.Events.insert ~db:ctx.db event
  let get ctx id = S.Events.get ~db:ctx.db id

  let update ctx language id event =
    let* old = S.Events.get ~db:ctx.db id in
    S.Events.update ~db:ctx.db (Event.update language old event)

  let delete ctx id = S.Events.delete ~db:ctx.db id
end

type form = {
  form : Form.id Form.t;
  event : Event.id Event.t option;
  answers : Form.Answer.t list;
}

type forms = (Event.id Event.t option * Form.id Form.t) list

let builtin =
  Lwt_result.fail (Error.Conflict "built-in questions are defined in code")

module Forms
    (Context : Context)
    (S : sig
      module Events : Stores.Events with type db = Context.db
      module Forms : Stores.Forms with type db = Context.db
      module Answers : Stores.Answers with type db = Context.db
    end) =
struct
  open Context

  let list ctx () : forms io =
    let* events = S.Events.list ~db:ctx.db in
    let* profile = S.Forms.profile ~db:ctx.db in
    Lwt_result.return
      (List.concat_map
         (fun (e : _ Event.t) -> List.map (fun f -> (Some e, f)) e.forms)
         events
      @ List.map (fun f -> (None, f)) profile)

  let locate ctx id =
    let* events = S.Events.list ~db:ctx.db in
    match Event.locate events id with
    | Some (e, f) -> Lwt_result.return (Some e, f)
    | None -> Lwt_result.map (fun f -> (None, f)) (S.Forms.get ~db:ctx.db id)

  let get ctx id =
    let* event, form = locate ctx id in
    let* answers = S.Answers.list ~db:ctx.db form.questions in
    Lwt_result.return { form; event; answers }

  let custom ctx id =
    let* event, (form : _ Form.t) = locate ctx id in
    match form.builtin with
    | None -> Lwt_result.return (event, form)
    | Some _ -> builtin

  let create ctx event form = S.Forms.insert ~db:ctx.db (Some event) form

  let update ctx language id title =
    let* _, form = custom ctx id in
    S.Forms.rename ~db:ctx.db id (Localised.update language title form.title)

  let delete ctx id =
    let* event, _ = custom ctx id in
    let* () = S.Forms.delete ~db:ctx.db id in
    Lwt_result.return (Option.map (fun (e : _ Event.t) -> e.id) event)
end

type revision =
  | Saved of Form.id
  | Lossy of {
      form : Form.id;
      language : Language.t;
      question : (Form.Question.id, Form.Choice.id option) Form.Question.t;
      lost : (User.id User.t * Form.Answer.t) list;
    }

module Questions
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Forms : Stores.Forms with type db = Context.db
      module Questions : Stores.Questions with type db = Context.db
      module Answers : Stores.Answers with type db = Context.db
    end) =
struct
  open Context

  let form ctx id = S.Questions.form ~db:ctx.db id
  let create ctx form question = S.Questions.insert ~db:ctx.db form question

  let custom ctx id =
    let* q = S.Questions.get ~db:ctx.db id in
    match Form.Question.builtin q with
    | None -> Lwt_result.return q
    | Some _ -> builtin

  let update ctx language id (draft, confirmed) =
    let* old = custom ctx id in
    let revised = Form.Question.update language old draft in
    let* answers = S.Answers.of_question ~db:ctx.db old in
    let* form = S.Questions.form ~db:ctx.db id in
    match Form.Answer.revise answers revised ~confirmed with
    | Lossy lost ->
        let* households = S.Households.list ~db:ctx.db in
        Lwt_result.return
          (Lossy
             {
               form;
               language;
               question = revised;
               lost =
                 List.filter_map
                   (fun (u : _ User.t) ->
                     Option.map
                       (fun a -> (u, a))
                       (List.find_opt (fun a -> Form.Answer.user a = u.id) lost))
                   (Household.users households);
             })
    | Save dropping ->
        let* () = S.Answers.revise ~db:ctx.db revised ~dropping in
        Lwt_result.return (Saved form)

  let move ctx id direction =
    let* f = S.Questions.form ~db:ctx.db id in
    let* form = S.Forms.get ~db:ctx.db f in
    let* () =
      S.Questions.reorder ~db:ctx.db (Form.move id direction form).questions
    in
    Lwt_result.return f

  let delete ctx id =
    let* _ = custom ctx id in
    let* form = S.Questions.form ~db:ctx.db id in
    let* () = S.Questions.delete ~db:ctx.db id in
    Lwt_result.return form
end

type translations = {
  untranslated : (Localised.id * Text.t Localised.t) list;
  stale : (Localised.id * Text.t Localised.t) list;
  translated : (Localised.id * Text.t Localised.t) Listing.page;
}

module Translations
    (Context : Context)
    (S : sig
      module Texts : Stores.Texts with type db = Context.db
    end) =
struct
  open Context

  let list ctx args =
    Lwt_result.map
      (fun texts ->
        let untranslated, stale, translated =
          List.fold_right
            (fun ((_, text) as entry) (untranslated, stale, translated) ->
              match Localised.status text with
              | Untranslated -> (entry :: untranslated, stale, translated)
              | Stale -> (untranslated, entry :: stale, translated)
              | Translated -> (untranslated, stale, entry :: translated))
            texts ([], [], [])
        in
        { untranslated; stale; translated = Listing.of_list args translated })
      (S.Texts.list ~db:ctx.db)

  let get ctx id = S.Texts.get ~db:ctx.db id
  let use ctx id = S.Texts.use ~db:ctx.db id

  let update ctx id translations =
    let* text = S.Texts.get ~db:ctx.db id in
    S.Texts.update ~db:ctx.db id
      (List.fold_left
         (fun text (language, translation) ->
           Localised.translate language translation text)
         text translations)
end

type overview = {
  events : Event.user Lists.non_empty list;
  households : Household.t list;
}

type answers = {
  households : Household.t list;
  answers : Form.Answer.t list;
  event : Event.id Event.t option;
  form : Form.id Form.t option;
  forms : Form.id Form.t list;
  audience : User.id User.t list;
  question :
    ((Form.Question.id, Form.Choice.id) Form.Question.t
    * (Form.Choice.id Form.Choice.t * User.id User.t list) list)
    option;
}

module Responses
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Events : Stores.Events with type db = Context.db
      module Event_users : Stores.Event_users with type db = Context.db
      module Forms : Stores.Forms with type db = Context.db
      module Answers : Stores.Answers with type db = Context.db
    end) =
struct
  open Context

  let overview ctx event =
    let* event_users =
      match event with
      | Some id -> S.Event_users.of_event ~db:ctx.db id
      | None -> S.Event_users.list ~db:ctx.db
    in
    let* households = S.Households.list ~db:ctx.db in
    Lwt_result.return
      {
        events = Lists.group (fun (r : Event.user) -> r.event.id) event_users;
        households;
      }

  let scope ctx (scope : Event.Scope.t) =
    let db = ctx.db in
    match scope with
    | Event id ->
        let* e = S.Events.get ~db id in
        let* profile = S.Forms.profile ~db in
        Lwt_result.return (Some e, None, profile @ e.forms)
    | Form id -> (
        let* events = S.Events.list ~db in
        match Event.locate events id with
        | Some (e, f) -> Lwt_result.return (Some e, Some f, [ f ])
        | None ->
            let* f = S.Forms.get ~db id in
            Lwt_result.return (None, Some f, [ f ]))

  let answers ctx selected question =
    let db = ctx.db in
    let* households = S.Households.list ~db in
    let* event, form, forms = scope ctx selected in
    let* audience =
      match event with
      | Some e ->
          Lwt_result.map Event.accepted (S.Event_users.of_event ~db e.id)
      | None -> Lwt_result.return (Household.users households)
    in
    let asked = Form.questions forms in
    let* answers =
      S.Answers.of_users ~db asked
        (List.map (fun (u : _ User.t) -> u.id) audience)
    in
    let question =
      Option.map
        (fun q -> (q, Form.Answer.by_choice q audience answers))
        (match
           Option.bind question (fun id ->
               List.find_opt (fun q -> Form.Question.id q = id) asked)
         with
        | Some q -> Some q
        | None -> List.nth_opt asked 0)
    in
    Lwt_result.return
      { households; answers; event; form; forms; audience; question }
end

module Admins
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Users : Stores.Users with type db = Context.db
      module Links : Stores.Links with type db = Context.db
    end) =
struct
  open Context

  let links ctx =
    let* links = S.Links.list ~db:ctx.db in
    Lwt_result.return
      (List.concat_map
         (fun (l : Auth.id Auth.link) ->
           List.filter_map
             (fun (u : _ User.t) -> if u.admin then Some (u, l) else None)
             (Lists.to_list l.users))
         links)

  let admit ctx user =
    let* households = S.Households.list ~db:ctx.db in
    match
      List.filter (fun (u : _ User.t) -> u.admin) (Household.users households)
    with
    | _ :: _ -> Lwt_result.fail (Error.Conflict "an admin already exists")
    | [] -> (
        let* id = S.Households.create ~db:ctx.db user in
        let* h = S.Households.get ~db:ctx.db id in
        let* () = S.Users.promote ~db:ctx.db h.users.head.id in
        match Auth.make h ~links:[] [ h.users.head.id ] with
        | Some l -> S.Links.insert ~db:ctx.db l
        | None ->
            Lwt_result.fail
              (Error.Conflict "the new admin could not be given a link"))
end
