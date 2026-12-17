open Platform.Service
open Port
open Domain

type view = {
  event_users : Event.user list;
  profile : (Form.Question.id, Form.Choice.id) Form.Question.t list;
  answers : Form.Answer.t list;
  address : Address.complete Address.t option;
}

let ( let* ) = Lwt_result.bind

module Make
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Forms : Stores.Forms with type db = Context.db
      module Event_users : Stores.Event_users with type db = Context.db
      module Answers : Stores.Answers with type db = Context.db
    end) =
struct
  open Context

  let get ctx (link : _ Auth.link) (user : _ User.t) =
    let db = ctx.db in
    let* event_users = S.Event_users.of_users ~db [ user.id ] in
    let* profile = Lwt_result.map Form.questions (S.Forms.profile ~db) in
    let* answers = S.Answers.of_users ~db profile [ user.id ] in
    let* household = S.Households.get ~db link.household in
    Lwt_result.return
      { event_users; profile; answers; address = household.settings.address }

  let update ctx (link : _ Auth.link) = function
    | ({
         user;
         stage =
           Replied { event_users; step = Confirm { answers; profile; address } };
       } :
        Welcome.t) -> (
        let db = ctx.db in
        let* current = S.Event_users.of_users ~db [ user.id ] in
        match Welcome.start user current with
        | None -> Lwt_result.return Responses.Outdated
        | Some _ ->
            let* () =
              S.Event_users.update ~db
                (Platform.Proof.Lists.to_list event_users)
                answers
            in
            let* () = S.Answers.save_profile ~db user.id profile in
            let* h = S.Households.get ~db link.household in
            let* () =
              S.Households.update ~db
                (Household.update h { h.settings with address })
            in
            Lwt_result.return Responses.Sent)
    | _ -> Lwt_result.fail (Error.Conflict "rsvp not confirmed")
end
