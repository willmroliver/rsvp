open Platform.Service
open Port
open Domain

let ( let* ) = Lwt_result.bind

module Make
    (Context : Context)
    (S : sig
      module Forms : Stores.Forms with type db = Context.db
      module Questions : Stores.Questions with type db = Context.db
      module Responses : Stores.Responses with type db = Context.db
    end) =
struct
  module F = S.Forms
  module Q = S.Questions
  module R = S.Responses
  open Context

  let lift = function
    | Ok v -> Lwt_result.return v
    | Error e -> Lwt_result.fail (Error.Backend e)

  let form ctx =
    let* title = lift Profile.title in
    let* found = F.builtin ~db:ctx.db Profile.form in
    match found with
    | Some (f : _ Form.form) ->
        let* () =
          if f.title = title then Lwt_result.return ()
          else F.rename ~db:ctx.db f.id title
        in
        Lwt_result.return f.id
    | None ->
        F.insert ~db:ctx.db
          {
            id = ();
            owner = Profile;
            builtin = Some Profile.form;
            title;
            questions = [];
          }

  let question ctx form (Question.Question d as draft) =
    let name = Option.value ~default:"" d.builtin in
    let* found = Q.builtin ~db:ctx.db form name in
    match found with
    | None -> Lwt_result.map ignore (Q.insert ~db:ctx.db form draft)
    | Some old when Question.same old draft -> Lwt_result.return ()
    | Some old -> (
        let revised = Question.revise old d.prompt d.kind in
        let* answers = R.of_question ~db:ctx.db old in
        match Answer.revise answers revised ~confirmed:false with
        | Save dropping -> R.revise ~db:ctx.db revised ~dropping
        | Lossy lost ->
            Lwt_result.fail
              (Error.Conflict
                 (Printf.sprintf
                    "built-in question %S changed in a way that would drop %d \
                     answers; keep the old options or migrate those answers \
                     first"
                    name (List.length lost))))

  let ensure ctx =
    let* form = form ctx in
    let* questions = lift Profile.questions in
    let rec each = function
      | [] -> Lwt_result.return ()
      | q :: qs ->
          let* () = question ctx form q in
          each qs
    in
    each questions
end
