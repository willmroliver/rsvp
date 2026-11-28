open Common
open Domain

module type Repo = sig
  type db

  val household : db:db -> Household.id -> Household.t io
  val events : db:db -> Event.id Event.event list io
  val forms : db:db -> Household.id -> Form.id Form.form list io

  val responses :
    db:db ->
    Question.id Question.question list ->
    Household.id ->
    (Rsvp.response list * Answer.t list) io

  val submit : db:db -> Rsvp.submission -> unit io
end

type outcome = Sent | Outdated

type view = {
  household : Household.t;
  events : Event.id Event.event list;
  forms : Form.id Form.form list;
  responses : Rsvp.response list;
  answers : Answer.t list;
}

let ( let* ) = Lwt_result.bind

module Make (Context : Context) (Repo : Repo with type db = Context.db) = struct
  open Context

  let load ctx id =
    let db = ctx.db in
    let* household = Repo.household ~db id in
    let* all = Repo.events ~db in
    let* forms = Repo.forms ~db id in
    let* responses, answers = Repo.responses ~db (Form.questions forms) id in
    Lwt_result.return
      {
        household;
        events =
          List.filter
            (fun (e : _ Event.event) -> List.mem e.id household.invited)
            all;
        forms;
        responses;
        answers;
      }

  let submit ctx (v : view) = function
    | Some submission ->
        Repo.submit ~db:ctx.db submission |> Lwt_result.map (fun () -> Sent)
    | None -> Lwt_result.return Outdated
end
