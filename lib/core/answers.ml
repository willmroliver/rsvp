open Port
open Domain
open Lwt_result.Syntax

module Make
    (Context : Context)
    (S : sig
      module Events : Stores.Events with type db = Context.db
      module Event_users : Stores.Event_users with type db = Context.db
      module Forms : Stores.Forms with type db = Context.db
      module Answers : Stores.Answers with type db = Context.db
    end) =
struct
  open Context

  let asked ctx (link : _ Auth.link) id =
    let* events = S.Events.list ~db:ctx.db in
    match Event.locate events id with
    | Some (e, form) ->
        let* event_users = S.Event_users.of_event ~db:ctx.db e.id in
        Lwt_result.return
          ( form,
            List.filter_map
              (fun (u : _ User.t) -> Auth.user link u.id)
              (Event.accepted event_users) )
    | None ->
        let* form = S.Forms.get ~db:ctx.db id in
        Lwt_result.return (form, Proof.Lists.to_list link.users)

  let split ~by people =
    List.partition_map
      (fun (u : _ User.t) ->
        match User.editable ~by u with [] -> Either.Right u | _ :: _ -> Left u)
      people

  let get ctx link ~by id =
    let* (form : _ Form.t), people = asked ctx link id in
    match people with
    | [] -> Lwt_result.fail Error.Not_found
    | _ :: _ ->
        let* answers =
          S.Answers.of_users ~db:ctx.db form.questions
            (List.map (fun (u : _ User.t) -> u.id) people)
        in
        let paired =
          List.map (fun (u : _ User.t) -> (u, Form.Answer.of_user u.id answers))
        in
        let answering, others = split ~by people in
        Lwt_result.return (form, paired answering, paired others)

  let update ctx link ~by id answers =
    let* _, people = asked ctx link id in
    let answering, _ = split ~by people in
    let mine = List.map (fun (u : _ User.t) -> u.id) answering in
    match
      ( mine,
        List.partition_map
          (fun a ->
            match List.find_opt (( = ) (Form.Answer.user a)) mine with
            | Some _ -> Either.Left a
            | None -> Right a)
          answers )
    with
    | _ :: _, (answers, []) -> S.Answers.save ~db:ctx.db mine id answers
    | [], _ | _, (_, _ :: _) ->
        Lwt_result.fail (Error.Conflict "only they can answer for themselves")
end
