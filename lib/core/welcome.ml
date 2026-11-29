module Replies = Rsvp
module Details = Profile
open Platform.Service
open Port
open Domain

type view = {
  rsvp : Replies.view;
  profile : Question.id Question.question list;
  answers : Answer.t list;
}

let ( let* ) = Lwt_result.bind

module Make
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Users : Stores.Users with type db = Context.db
      module Events : Stores.Events with type db = Context.db
      module Forms : Stores.Forms with type db = Context.db
      module Responses : Stores.Responses with type db = Context.db
    end) =
struct
  module R = Replies.Make (Context) (S)
  module D = Details.Make (Context) (S)
  module P = Stores.Profile_questions (S.Forms) (S.Responses)
  open Context

  let load ctx (link : _ Auth.link) =
    let* rsvp = R.load ctx link in
    let* profile = P.questions ~db:ctx.db in
    let* answers = P.answers ~db:ctx.db profile link.household in
    Lwt_result.return
      { rsvp; profile; answers = Answer.of_users link.users answers }

  let submit ctx (link : _ Auth.link) = function
    | Welcome.Confirm { user; replies; answers; profile; address } -> (
        let* v = R.load ctx link in
        if Rsvp.replied v.responses user.id then
          Lwt_result.return Replies.Outdated
        else
          match
            Option.bind (Household.only v.household [ user.id ]) (fun h ->
                Rsvp.submit h v.forms replies answers)
          with
          | None ->
              Lwt_result.fail
                (Error.Conflict "rsvp does not cover the invitation")
          | Some submission ->
              let* () = S.Responses.submit ~db:ctx.db submission in
              let* () = S.Responses.save_profile ~db:ctx.db user.id profile in
              let* () = D.readdress ctx link address in
              Lwt_result.return Replies.Sent)
    | _ -> Lwt_result.fail (Error.Conflict "rsvp not confirmed")
end
