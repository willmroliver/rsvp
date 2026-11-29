open Platform.Service
open Port
open Domain

let ( let* ) = Lwt_result.bind

type profile = {
  household : Household.t;
  questions : Form.Question.id Form.Question.t list;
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

let conflict m = Lwt_result.fail (Error.Conflict m)

type household = {
  profile : profile;
  events : Event.id Event.t list;
  invited : Event.id list;
  links : Auth.id Auth.link list;
}

let members (h : Household.t) =
  List.map (fun (u : _ User.t) -> u.id) (Platform.Proof.Lists.to_list h.users)

let invited event_users =
  List.map
    (fun (g : Event.user Platform.Proof.Lists.non_empty) -> g.head.event.id)
    (Platform.Proof.Lists.group
       (fun (r : Event.user) -> r.event.id)
       event_users)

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
  module H = S.Households
  module G = S.Event_users
  module E = S.Events
  module F = S.Forms
  module L = S.Links
  open Context
  module P = Stores.Profile_questions (F) (S.Answers)

  let list ctx args = H.page ~db:ctx.db args
  let create ctx user = H.create ~db:ctx.db user

  let of_user ctx g =
    let* h = H.of_user ~db:ctx.db g in
    Lwt_result.return h.id

  let get ctx id =
    let* household = H.get ~db:ctx.db id in
    let* questions = P.questions ~db:ctx.db in
    let* answers = P.answers ~db:ctx.db questions (members household) in
    let* events = E.list ~db:ctx.db in
    let* invitations = G.of_users ~db:ctx.db (members household) in
    let* links = L.of_household ~db:ctx.db id in
    Lwt_result.return
      {
        profile =
          profile household questions
            (Platform.Proof.Lists.to_list household.users)
            answers;
        events;
        invited = invited invitations;
        links;
      }

  let update ctx id settings =
    let* h = H.get ~db:ctx.db id in
    match Household.update h settings with
    | Some h -> H.update ~db:ctx.db h
    | None -> conflict "fewer seats than guests"

  let join ctx id user =
    let* h = H.get ~db:ctx.db id in
    match Household.join h user with
    | Some j ->
        let* event_users = G.of_users ~db:ctx.db (members h) in
        H.join ~db:ctx.db j (invited event_users)
    | None -> conflict "every seat is taken"

  let invite ctx id events =
    let* h = H.get ~db:ctx.db id in
    G.replace ~db:ctx.db (members h) events

  let link ctx id users =
    let* h = H.get ~db:ctx.db id in
    let* links = L.of_household ~db:ctx.db id in
    match Auth.make h ~links users with
    | Some l -> L.insert ~db:ctx.db l
    | None -> conflict "a link needs people from this household without one"

  let relink ctx id users =
    let* l = L.get ~db:ctx.db id in
    let* h = H.get ~db:ctx.db l.household in
    let* links = L.of_household ~db:ctx.db h.id in
    match Auth.rescope h ~links l users with
    | Some l' ->
        let* () = L.update ~db:ctx.db l' in
        Lwt_result.return h.id
    | None -> conflict "a link needs people from this household without one"

  let household_of_link ctx id =
    let* l = L.get ~db:ctx.db id in
    Lwt_result.return l.household

  let unlink ctx id =
    let* l = L.get ~db:ctx.db id in
    let* () = L.delete ~db:ctx.db id in
    Lwt_result.return l.household

  let delete ctx id = H.delete ~db:ctx.db id
end

module Users
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Users : Stores.Users with type db = Context.db
      module Forms : Stores.Forms with type db = Context.db
      module Answers : Stores.Answers with type db = Context.db
    end) =
struct
  module H = S.Households
  module G = S.Users
  module F = S.Forms
  open Context
  module P = Stores.Profile_questions (F) (S.Answers)

  let questions ctx = P.questions ~db:ctx.db

  let update ctx id ((user : User.draft User.t), answers) =
    let* h = H.of_user ~db:ctx.db id in
    let* () = G.update ~db:ctx.db { user with id } in
    let* () = S.Answers.save_profile ~db:ctx.db id answers in
    Lwt_result.return h.id

  let remove ctx id =
    let* h = H.of_user ~db:ctx.db id in
    match Household.remove h id with
    | Some Emptied ->
        let* () = H.delete ~db:ctx.db h.id in
        Lwt_result.return None
    | Some (Remains _) ->
        let* () = G.delete ~db:ctx.db id in
        Lwt_result.return (Some h.id)
    | None -> Lwt_result.fail Error.Not_found
end

module Events
    (Context : Context)
    (S : sig
      module Events : Stores.Events with type db = Context.db
      module Forms : Stores.Forms with type db = Context.db
    end) =
struct
  module E = S.Events
  module F = S.Forms
  open Context

  let list ctx () = E.list ~db:ctx.db
  let create ctx event = E.insert ~db:ctx.db event
  let get ctx id = E.get ~db:ctx.db id

  let update ctx id (event : Event.draft Event.t) =
    E.update ~db:ctx.db { event with id }

  let delete ctx id = E.delete ~db:ctx.db id
  let add_form ctx event form = F.insert ~db:ctx.db (Some event) form
end

type form = {
  form : Form.id Form.t;
  event : Event.id Event.t option;
  answers : Form.Answer.t list;
}

type forms = (Event.id Event.t option * Form.id Form.t) list

type revision =
  | Saved of Form.id
  | Lossy of {
      form : Form.id;
      question : Form.Question.id Form.Question.t;
      lost : (User.id User.t * Text.t list) list;
    }

module Forms
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Events : Stores.Events with type db = Context.db
      module Forms : Stores.Forms with type db = Context.db
      module Questions : Stores.Questions with type db = Context.db
      module Answers : Stores.Answers with type db = Context.db
    end) =
struct
  module H = S.Households
  module E = S.Events
  module F = S.Forms
  module Q = S.Questions
  module R = S.Answers
  open Context

  let builtin =
    Lwt_result.fail (Error.Conflict "built-in questions are defined in code")

  let list ctx () : forms io =
    let* events = E.list ~db:ctx.db in
    let* profile = F.profile ~db:ctx.db in
    Lwt_result.return
      (List.concat_map
         (fun (e : _ Event.t) -> List.map (fun f -> (Some e, f)) e.forms)
         events
      @ List.map (fun f -> (None, f)) profile)

  let locate ctx id =
    let* events = E.list ~db:ctx.db in
    match Event.locate events id with
    | Some (e, f) -> Lwt_result.return (Some e, f)
    | None -> Lwt_result.map (fun f -> (None, f)) (F.get ~db:ctx.db id)

  let get ctx id =
    let* event, form = locate ctx id in
    let* answers = R.list ~db:ctx.db form.questions in
    Lwt_result.return { form; event; answers }

  let editable ctx id =
    let* event, (form : _ Form.t) = locate ctx id in
    match form.builtin with
    | None -> Lwt_result.return event
    | Some _ -> builtin

  let rename ctx id title =
    let* _ = editable ctx id in
    F.rename ~db:ctx.db id title

  let delete ctx id =
    let* event = editable ctx id in
    let* () = F.delete ~db:ctx.db id in
    Lwt_result.return (Option.map (fun (e : _ Event.t) -> e.id) event)

  let ask ctx form question = Q.insert ~db:ctx.db form question
  let form_of ctx id = Q.form ~db:ctx.db id

  let question ctx id =
    let* q = Q.get ~db:ctx.db id in
    match Form.Question.builtin q with
    | None -> Lwt_result.return q
    | Some _ -> builtin

  let revise ctx id
      ( (Form.Question.Question d : Form.Question.draft Form.Question.t),
        confirmed ) =
    let* old = question ctx id in
    let revised = Form.Question.revise old d.prompt d.kind in
    let* answers = R.of_question ~db:ctx.db old in
    let* form = Q.form ~db:ctx.db id in
    match Form.Answer.revise answers revised ~confirmed with
    | Lossy lost ->
        let* households = H.list ~db:ctx.db in
        Lwt_result.return
          (Lossy
             {
               form;
               question = revised;
               lost =
                 List.filter_map
                   (fun (u : _ User.t) ->
                     Option.map
                       (fun (Form.Answer.Answer a) ->
                         (u, Form.Question.values a.kind a.value))
                       (List.find_opt (fun a -> Form.Answer.user a = u.id) lost))
                   (Household.users households);
             })
    | Save dropping ->
        let* () = R.revise ~db:ctx.db revised ~dropping in
        Lwt_result.return (Saved form)

  let move ctx id direction =
    let* f = Q.form ~db:ctx.db id in
    let* form = F.get ~db:ctx.db f in
    let* () = Q.reorder ~db:ctx.db (Form.move id direction form).questions in
    Lwt_result.return f

  let unask ctx id =
    let* _ = question ctx id in
    let* form = Q.form ~db:ctx.db id in
    let* () = Q.delete ~db:ctx.db id in
    Lwt_result.return form
end

type overview = {
  events : Event.user Platform.Proof.Lists.non_empty list;
  households : Household.t list;
}

type answers = {
  households : Household.t list;
  answers : Form.Answer.t list;
  event : Event.id Event.t option;
  form : Form.id Form.t option;
  forms : Form.id Form.t list;
  audience : User.id User.t list;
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

  let overview ctx () =
    let db = ctx.db in
    let* rows = S.Event_users.list ~db in
    let* households = S.Households.list ~db in
    Lwt_result.return
      {
        events =
          Platform.Proof.Lists.group (fun (r : Event.user) -> r.event.id) rows;
        households;
      }

  let answers ctx scope =
    let db = ctx.db in
    let* households = S.Households.list ~db in
    let* profile = S.Forms.profile ~db in
    let* event, form, forms =
      match (scope : Event.Scope.t) with
      | Event id ->
          let* e = S.Events.get ~db id in
          Lwt_result.return (Some e, None, profile @ e.forms)
      | Form id -> (
          let* events = S.Events.list ~db in
          match Event.locate events id with
          | Some (e, f) -> Lwt_result.return (Some e, Some f, [ f ])
          | None ->
              let* f = S.Forms.get ~db id in
              Lwt_result.return (None, Some f, [ f ]))
    in
    let* audience =
      Option.fold
        ~none:(Lwt_result.return (Household.users households))
        ~some:(fun (e : _ Event.t) ->
          Lwt_result.map Event.accepted (S.Event_users.of_event ~db e.id))
        event
    in
    let* answers =
      S.Answers.of_users ~db (Form.questions forms)
        (List.map (fun (u : _ User.t) -> u.id) audience)
    in
    Lwt_result.return { households; answers; event; form; forms; audience }
end

module Admins
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Users : Stores.Users with type db = Context.db
      module Links : Stores.Links with type db = Context.db
    end) =
struct
  module H = S.Households
  module L = S.Links
  open Context

  let users (h : Household.t) = Platform.Proof.Lists.to_list h.users

  let links ctx =
    let* links = L.list ~db:ctx.db in
    Lwt_result.return
      (List.concat_map
         (fun (l : Auth.id Auth.link) ->
           List.filter_map
             (fun (u : _ User.t) -> if u.admin then Some (u, l) else None)
             (Platform.Proof.Lists.to_list l.users))
         links)

  let admit ctx user =
    let* households = H.list ~db:ctx.db in
    if
      List.exists
        (fun h -> List.exists (fun (u : _ User.t) -> u.admin) (users h))
        households
    then conflict "an admin already exists"
    else
      let* id = H.create ~db:ctx.db user in
      let* h = H.get ~db:ctx.db id in
      let* () = S.Users.promote ~db:ctx.db h.users.head.id in
      match Auth.make h ~links:[] [ h.users.head.id ] with
      | Some l -> L.insert ~db:ctx.db l
      | None -> conflict "the new admin could not be given a link"
end
