open Platform.Service
open Port
open Domain
open Lwt_result.Syntax

type content = {
  title : Text.t Localised.t;
  questions : (Form.Question.draft, Form.Choice.draft) Form.Question.t list;
  mails : (Mail.hook * (Mail.draft, unit) Mail.t) list;
}

let profile = "profile"

module Make
    (Context : Context)
    (S : sig
      module Forms : Stores.Forms with type db = Context.db
      module Questions : Stores.Questions with type db = Context.db
      module Answers : Stores.Answers with type db = Context.db
      module Mails : Stores.Mails with type db = Context.db
      module Hooks : Stores.Hooks with type db = Context.db
    end) =
struct
  open Context

  let form ctx title =
    let* found = S.Forms.builtin ~db:ctx.db profile in
    match found with
    | Some (f : _ Form.t) ->
        let* () = S.Forms.rename ~db:ctx.db f.id title in
        Lwt_result.return f.id
    | None ->
        S.Forms.insert ~db:ctx.db None
          { id = (); builtin = Some profile; title; questions = [] }

  let question ctx form (Form.Question.Question d as draft) =
    let name = Option.value ~default:"" d.builtin in
    let* found = S.Questions.builtin ~db:ctx.db form name in
    match found with
    | None -> Lwt_result.map ignore (S.Questions.insert ~db:ctx.db form draft)
    | Some old -> (
        let revised = Form.Question.revise old draft in
        let* answers = S.Answers.of_question ~db:ctx.db old in
        match Form.Answer.revise answers revised ~confirmed:false with
        | Save dropping -> S.Answers.revise ~db:ctx.db revised ~dropping
        | Lossy lost ->
            Lwt_result.fail
              (Error.Conflict
                 (Printf.sprintf
                    "built-in question %S changed in a way that would drop %d \
                     answers; keep the old choices or migrate those answers \
                     first"
                    name (List.length lost))))

  let rec each f = function
    | [] -> Lwt_result.return ()
    | x :: xs ->
        let* () = f x in
        each f xs

  let mail ctx (hook, draft) =
    let* id = S.Mails.insert ~db:ctx.db draft in
    S.Hooks.insert ~db:ctx.db hook id

  let ensure ctx content =
    let* form = form ctx content.title in
    let* () = each (question ctx form) content.questions in
    let* hooked = S.Hooks.list ~db:ctx.db in
    each (mail ctx)
      (List.filter_map
         (fun (hook, draft) ->
           match List.assoc_opt hook hooked with
           | Some _ -> None
           | None -> Some (hook, draft))
         content.mails)
end
