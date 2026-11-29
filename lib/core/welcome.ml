module Replies = Rsvp
module Details = Profile
open Platform.Service
open Port
open Domain

type view = {
  event_users : Event.user list;
  profile : Form.Question.id Form.Question.t list;
  answers : Form.Answer.t list;
  address : Address.complete Address.t option;
}

let ( let* ) = Lwt_result.bind

module Make
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Users : Stores.Users with type db = Context.db
      module Forms : Stores.Forms with type db = Context.db
      module Event_users : Stores.Event_users with type db = Context.db
      module Answers : Stores.Answers with type db = Context.db
    end) =
struct
  module R = Replies.Make (Context) (S)
  module D = Details.Make (Context) (S)
  module P = Stores.Profile_questions (S.Forms) (S.Answers)
  open Context

  let load ctx (link : _ Auth.link) (user : _ User.t) =
    let* event_users = R.mine ctx user in
    let* profile = P.questions ~db:ctx.db in
    let* answers = P.answers ~db:ctx.db profile [ user.id ] in
    let* household = S.Households.get ~db:ctx.db link.household in
    Lwt_result.return
      { event_users; profile; answers; address = household.settings.address }

  let submit ctx (link : _ Auth.link) = function
    | ({ user; event_users; stage = Confirm { answers; profile; address } } :
        Welcome.t) -> (
        let* current = R.mine ctx user in
        match Welcome.start user current with
        | None -> Lwt_result.return Replies.Outdated
        | Some _ ->
            let* () = S.Event_users.update ~db:ctx.db event_users answers in
            let* () = S.Answers.save_profile ~db:ctx.db user.id profile in
            let* () = D.readdress ctx link address in
            Lwt_result.return Replies.Sent)
    | _ -> Lwt_result.fail (Error.Conflict "rsvp not confirmed")
end
