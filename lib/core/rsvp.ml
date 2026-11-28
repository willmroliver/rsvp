open Platform.Service
open Port
open Domain

type outcome = Sent | Outdated

type view = {
  household : Household.t;
  events : Event.id Event.event list;
  forms : Form.id Form.form list;
  responses : Rsvp.response list;
  answers : Answer.t list;
}

let ( let* ) = Lwt_result.bind

module Make
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Events : Stores.Events with type db = Context.db
      module Forms : Stores.Forms with type db = Context.db
      module Responses : Stores.Responses with type db = Context.db
    end) =
struct
  module H = S.Households
  module E = S.Events
  module F = S.Forms
  module R = S.Responses
  open Context

  let load ctx (link : _ Auth.link) =
    let db = ctx.db in
    let* full = H.get ~db link.household in
    let* household =
      Lwt.return
        (Auth.household full link |> Option.to_result ~none:Error.Not_found)
    in
    let* all = E.all ~db in
    let* forms = F.of_household ~db link.household in
    let* responses, answers =
      R.of_household ~db (Form.questions forms) link.household
    in
    Lwt_result.return
      {
        household;
        events = Household.invited_events household all;
        forms;
        responses = Rsvp.of_users link.users responses;
        answers = Answer.of_users link.users answers;
      }

  let submit ctx (v : view) = function
    | Some submission ->
        R.submit ~db:ctx.db submission |> Lwt_result.map (fun () -> Sent)
    | None -> Lwt_result.return Outdated
end
