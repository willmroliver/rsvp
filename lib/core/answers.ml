open Port
open Domain
open Lwt_result.Syntax

type person = User.id User.t * Form.Answer.t list

type view = {
  form : Form.id Form.t;
  yours : person option;
  others : person list;
  locked : person list;
}

module Make
    (Context : Context)
    (S : sig
      module Event_users : Stores.Event_users with type db = Context.db
      module Forms : Stores.Forms with type db = Context.db
      module Answers : Stores.Answers with type db = Context.db
    end) =
struct
  open Context

  let asked ctx (link : _ Auth.link) id =
    let* (form : _ Form.t) = S.Forms.get ~db:ctx.db id in
    let+ event_users =
      match form.place with
      | Event e -> S.Event_users.of_event ~db:ctx.db e
      | Builtin _ | Alone -> Lwt_result.return []
    in
    ( form,
      Event.asked form event_users
        (fun (u : _ User.t) -> u.id)
        (Proof.Lists.to_list link.users) )

  let split ~by people =
    List.partition_map
      (fun (u : _ User.t) ->
        match User.editable ~by u with [] -> Either.Right u | _ :: _ -> Left u)
      people

  let get ctx link ~by id =
    let* form, people = asked ctx link id in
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
        let answerable, locked = split ~by people in
        let yours, others =
          List.partition_map
            (fun (u : _ User.t) ->
              match u.id with id when id = by -> Either.Left u | _ -> Right u)
            answerable
        in
        Lwt_result.return
          {
            form;
            yours = List.nth_opt (paired yours) 0;
            others = paired others;
            locked = paired locked;
          }

  let update ctx link ~by id answers =
    let* _, people = asked ctx link id in
    let answerable, _ = split ~by people in
    let mine = List.map (fun (u : _ User.t) -> u.id) answerable in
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
