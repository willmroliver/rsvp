open Port
open Domain
module Lists = Proof.Lists
open Lwt_result.Syntax

type overview = {
  by_event : Event.user Lists.non_empty list;
  households : Household.t list;
}

type answers = {
  households : Household.t list;
  answers : Form.Answer.t list;
  event : Event.(id t) option;
  form : Form.(id t) option;
  forms : Form.(id t) list;
  audience : User.t list;
  photos : Photo.(id t) list;
  question :
    (Form.((Question.id, Choice.id) Question.t)
    * (Form.Choice.(id t) * User.t list) list)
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

  let overview ctx ~access:(_ : User.admin) event =
    let* event_users =
      match event with
      | Some id -> S.Event_users.of_event ~db:ctx.db id
      | None -> S.Event_users.list ~db:ctx.db
    in
    let* households =
      S.Households.of_users ~db:ctx.db
        (List.map (fun (r : Event.user) -> r.user.id) event_users)
    in
    Lwt_result.return
      {
        by_event = Lists.group (fun (r : Event.user) -> r.event.id) event_users;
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

  let answers ctx ~access:(_ : User.admin) selected question =
    let db = ctx.db in
    let* event, form, forms = scope ctx selected in
    let* audience, households =
      match event with
      | Some e ->
          let* accepted =
            Lwt_result.map Event.accepted (S.Event_users.of_event ~db e.id)
          in
          let+ households =
            S.Households.of_users ~db (List.map User.id accepted)
          in
          (accepted, households)
      | None ->
          let+ households = S.Households.all ~db in
          (Household.users households, households)
    in
    let asked = Form.questions forms in
    let* answers = S.Answers.of_users ~db asked (List.map User.id audience) in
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
               (Form.Answer.of_question q answers))
           question)
    in
    Lwt_result.return
      { households; answers; event; form; forms; audience; question; photos }
end
