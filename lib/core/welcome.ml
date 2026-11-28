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

  let complete ctx link (submission, profiles, address) =
    let db = ctx.db in
    let* () = S.Responses.submit ~db submission in
    let* () =
      List.fold_left
        (fun saved (user, answers) ->
          let* () = saved in
          S.Responses.save_profile ~db user answers)
        (Lwt_result.return ()) profiles
    in
    D.readdress ctx link address

  let move ctx link = function
    | Welcome.Show step -> Lwt_result.return (Welcome.Show step)
    | Send None -> Lwt_result.return (Welcome.Send Replies.Outdated)
    | Send (Some done_) ->
        complete ctx link done_
        |> Lwt_result.map (fun () -> Welcome.Send Replies.Sent)
end
