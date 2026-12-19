open Platform.Service
open Port
open Domain

let ( let* ) = Lwt_result.bind

type view = {
  form : Form.id Form.t;
  event : Event.id Event.t option;
  answers : Form.Answer.t list;
}

type item = Event.id Event.t option * Form.id Form.t

let builtin =
  Lwt_result.fail (Error.Conflict "built-in questions are defined in code")

module Make
    (Context : Context)
    (S : sig
      module Events : Stores.Events with type db = Context.db
      module Forms : Stores.Forms with type db = Context.db
      module Answers : Stores.Answers with type db = Context.db
    end) =
struct
  open Context

  let list ctx () : item list io =
    let* events = S.Events.list ~db:ctx.db in
    let* profile = S.Forms.profile ~db:ctx.db in
    Lwt_result.return
      (List.concat_map
         (fun (e : _ Event.t) -> List.map (fun f -> (Some e, f)) e.forms)
         events
      @ List.map (fun f -> (None, f)) profile)

  let locate ctx id =
    let* events = S.Events.list ~db:ctx.db in
    match Event.locate events id with
    | Some (e, f) -> Lwt_result.return (Some e, f)
    | None -> Lwt_result.map (fun f -> (None, f)) (S.Forms.get ~db:ctx.db id)

  let get ctx id =
    let* event, form = locate ctx id in
    let* answers = S.Answers.list ~db:ctx.db form.questions in
    Lwt_result.return { form; event; answers }

  let custom ctx id =
    let* event, (form : _ Form.t) = locate ctx id in
    match form.builtin with
    | None -> Lwt_result.return (event, form)
    | Some _ -> builtin

  let create ctx event form = S.Forms.insert ~db:ctx.db (Some event) form

  let update ctx language id title =
    let* _, form = custom ctx id in
    S.Forms.rename ~db:ctx.db id (Localised.update language title form.title)

  let delete ctx id =
    let* event, _ = custom ctx id in
    let* () = S.Forms.delete ~db:ctx.db id in
    Lwt_result.return (Option.map (fun (e : _ Event.t) -> e.id) event)
end
