open Platform.Service
open Port
open Domain
module Lists = Platform.Proof.Lists

type outcome = Sent | Outdated

type view = {
  users : User.id User.t Lists.non_empty;
  event_users : Event.user list;
  events : Event.user Lists.non_empty list;
  answers : Form.Answer.t list;
}

let ( let* ) = Lwt_result.bind

module Make
    (Context : Context)
    (S : sig
      module Event_users : Stores.Event_users with type db = Context.db
      module Answers : Stores.Answers with type db = Context.db
    end) =
struct
  open Context

  let ids (link : _ Auth.link) =
    List.map (fun (u : _ User.t) -> u.id) (Lists.to_list link.users)

  let get ctx (link : _ Auth.link) =
    let db = ctx.db in
    let ids = ids link in
    let* event_users = S.Event_users.of_users ~db ids in
    let* answers =
      S.Answers.of_users ~db
        (Form.questions
           (List.concat_map (fun (r : Event.user) -> r.event.forms) event_users))
        ids
    in
    Lwt_result.return
      {
        users = link.users;
        event_users;
        events = Lists.group (fun (r : Event.user) -> r.event.id) event_users;
        answers;
      }

  let people ctx (link : _ Auth.link) =
    let* event_users = S.Event_users.of_users ~db:ctx.db (ids link) in
    Lwt_result.return
      (Lists.map
         (fun (u : _ User.t) ->
           ( u,
             Event.replied
               (List.filter
                  (fun (r : Event.user) -> r.user.id = u.id)
                  event_users) ))
         link.users)

  let of_user ctx (user : _ User.t) =
    S.Event_users.of_users ~db:ctx.db [ user.id ]

  let update ctx = function
    | Some (event_users, answers) ->
        S.Event_users.update ~db:ctx.db event_users answers
        |> Lwt_result.map (fun () -> Sent)
    | None -> Lwt_result.return Outdated
end
