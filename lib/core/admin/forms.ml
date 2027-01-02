open Port
open Domain
open Lwt_result.Syntax

type view = {
  form : Form.(id t);
  event : Event.(id t) option;
  answers : Form.Answer.t list;
}

type item = Event.(id t) option * Form.(id t)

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

  let list ctx ~access:(_ : User.admin) () : item list io =
    let* events = S.Events.list ~db:ctx.db in
    let* forms = S.Forms.list ~db:ctx.db in
    Lwt_result.return
      (List.map
         (fun (f : _ Form.t) ->
           ( (match f.place with
             | Event e -> List.find_opt (fun (x : _ Event.t) -> x.id = e) events
             | Builtin _ | Alone -> None),
             f ))
         forms)

  let locate ctx id =
    let* (form : _ Form.t) = S.Forms.get ~db:ctx.db id in
    match form.place with
    | Event e ->
        Lwt_result.map (fun e -> (Some e, form)) (S.Events.get ~db:ctx.db e)
    | Builtin _ | Alone -> Lwt_result.return (None, form)

  let get ctx ~access:(_ : User.admin) id =
    let* event, form = locate ctx id in
    let* answers = S.Answers.list ~db:ctx.db form.questions in
    Lwt_result.return { form; event; answers }

  let custom ctx id =
    let* event, (form : _ Form.t) = locate ctx id in
    match form.place with
    | Event _ | Alone -> Lwt_result.return (event, form)
    | Builtin _ -> builtin

  let create ctx ~access:(_ : User.admin) form = S.Forms.insert ~db:ctx.db form

  let update ctx ~access:(_ : User.admin) language id title =
    let* _, form = custom ctx id in
    S.Forms.rename ~db:ctx.db id (Localised.update language title form.title)

  let delete ctx ~access:(_ : User.admin) id =
    let* event, _ = custom ctx id in
    let* () = S.Forms.delete ~db:ctx.db id in
    Lwt_result.return (Option.map (fun (e : _ Event.t) -> e.id) event)
end
