open Platform.Service
open Port
open Domain

let ( let* ) = Lwt_result.bind

type letter = {
  mail : (Mail.id, Localised.id) Mail.t;
  events : Event.id Event.t list;
}

type recipient = {
  user : User.id User.t;
  email : Contact.email;
  link : Auth.id Auth.link;
  replies : Responses.view;
  joined : Event.id Event.t list;
}

let rec all f = function
  | [] -> Lwt_result.return []
  | x :: xs ->
      let* y = f x in
      let* ys = all f xs in
      Lwt_result.return (y :: ys)

module Make
    (Context : Context)
    (S : sig
      module Mails : Stores.Mails with type db = Context.db
      module Hooks : Stores.Hooks with type db = Context.db
      module Events : Stores.Events with type db = Context.db
      module Event_users : Stores.Event_users with type db = Context.db
      module Answers : Stores.Answers with type db = Context.db
    end) =
struct
  open Context
  module Responses = Responses.Make (Context) (S)

  let of_hook ctx hook =
    let* id = S.Hooks.get ~db:ctx.db hook in
    let* mail = S.Mails.get ~db:ctx.db id in
    let* events = S.Events.list ~db:ctx.db in
    Lwt_result.return { mail; events }

  let hooked ctx =
    all
      (fun hook ->
        Lwt_result.map (fun letter -> (hook, letter)) (of_hook ctx hook))
      Mail.hooks

  let recipient ctx (user, email, link) =
    let* replies = Responses.get ctx link in
    let* rows = Responses.of_user ctx user in
    Lwt_result.return
      { user; email; link; replies; joined = Event.calendar rows }

  let recipients ctx targets = all (recipient ctx) targets
end
