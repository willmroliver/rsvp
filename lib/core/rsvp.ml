open Platform.Service
open Port
open Domain
module Lists = Platform.Proof.Lists

type outcome = Sent | Outdated

type view = {
  users : User.id User.t Lists.non_empty;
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

  let load ctx (link : _ Auth.link) =
    let db = ctx.db in
    let ids =
      List.map (fun (u : _ User.t) -> u.id) (Lists.to_list link.users)
    in
    let* rows = S.Event_users.of_users ~db ids in
    let* answers =
      S.Answers.of_users ~db
        (Form.questions
           (List.concat_map (fun (r : Event.user) -> r.event.forms) rows))
        ids
    in
    Lwt_result.return
      {
        users = link.users;
        events = Lists.group (fun (r : Event.user) -> r.event.id) rows;
        answers;
      }

  let mine ctx (user : _ User.t) = S.Event_users.of_users ~db:ctx.db [ user.id ]

  let submit ctx = function
    | Some (replies, answers) ->
        S.Event_users.update ~db:ctx.db replies answers
        |> Lwt_result.map (fun () -> Sent)
    | None -> Lwt_result.return Outdated
end
