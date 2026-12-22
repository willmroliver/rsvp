open Port
open Domain
module Lists = Proof.Lists
open Lwt_result.Syntax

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
  photos : Photo.id Photo.t list;
  question :
    ((Form.Question.id, Form.Choice.id) Form.Question.t
    * (Form.Choice.id Form.Choice.t * User.id User.t list) list)
    option;
}

module Make
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Events : Stores.Events with type db = Context.db
      module Event_users : Stores.Event_users with type db = Context.db
      module Forms : Stores.Forms with type db = Context.db
      module Answers : Stores.Answers with type db = Context.db
      module Photos : Stores.Photos with type db = Context.db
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
        let* (f : _ Form.t) = S.Forms.get ~db id in
        match f.place with
        | Event e ->
            let* e = S.Events.get ~db e in
            Lwt_result.return (Some e, Some f, [ f ])
        | Builtin _ | Alone -> Lwt_result.return (None, Some f, [ f ]))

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
    let* photos =
      S.Photos.of_ids ~db
        (Option.fold ~none:[]
           ~some:(fun (q, _) ->
             List.concat_map Form.Answer.photos
               (Form.Answer.to_question q answers))
           question)
    in
    Lwt_result.return
      {
        households;
        answers;
        event;
        form;
        forms;
        audience;
        question;
        photos = Photo.chronological photos;
      }
end
