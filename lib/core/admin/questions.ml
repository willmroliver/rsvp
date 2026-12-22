open Port
open Domain
open Lwt_result.Syntax

type revision =
  | Saved of Form.id
  | Lossy of {
      form : Form.id;
      language : Language.t;
      question : (Form.Question.id, Form.Choice.id option) Form.Question.t;
      lost : (User.id User.t * Form.Answer.t) list;
    }

module Make
    (Context : Context)
    (S : sig
      module Households : Stores.Households with type db = Context.db
      module Forms : Stores.Forms with type db = Context.db
      module Questions : Stores.Questions with type db = Context.db
      module Answers : Stores.Answers with type db = Context.db
    end) =
struct
  open Context

  let form ctx id = S.Questions.form ~db:ctx.db id

  let placed ctx form question =
    let* (f : _ Form.t) = S.Forms.get ~db:ctx.db form in
    Option.fold
      ~none:
        (Lwt_result.fail
           (Error.Conflict "photos are asked on a form of their own"))
      ~some:Lwt_result.return
      (Form.accepts f.place question)

  let create ctx form question =
    let* question = placed ctx form question in
    S.Questions.insert ~db:ctx.db form question

  let custom ctx id =
    let* q = S.Questions.get ~db:ctx.db id in
    match Form.Question.builtin q with
    | None -> Lwt_result.return q
    | Some _ -> Forms.builtin

  let update ctx language id (draft, confirmed) =
    let* old = custom ctx id in
    let* form = S.Questions.form ~db:ctx.db id in
    let* revised = placed ctx form (Form.Question.update language old draft) in
    let* answers = S.Answers.of_question ~db:ctx.db old in
    match Form.Answer.revise answers revised ~confirmed with
    | Lossy lost ->
        let* households = S.Households.list ~db:ctx.db in
        Lwt_result.return
          (Lossy
             {
               form;
               language;
               question = revised;
               lost =
                 List.filter_map
                   (fun (u : _ User.t) ->
                     Option.map
                       (fun a -> (u, a))
                       (List.find_opt (fun a -> Form.Answer.user a = u.id) lost))
                   (Household.users households);
             })
    | Save dropping ->
        let* () = S.Answers.revise ~db:ctx.db revised ~dropping in
        Lwt_result.return (Saved form)

  let move ctx id direction =
    let* f = S.Questions.form ~db:ctx.db id in
    let* form = S.Forms.get ~db:ctx.db f in
    let* () =
      S.Questions.reorder ~db:ctx.db (Form.move id direction form).questions
    in
    Lwt_result.return f

  let delete ctx id =
    let* _ = custom ctx id in
    let* form = S.Questions.form ~db:ctx.db id in
    let* () = S.Questions.delete ~db:ctx.db id in
    Lwt_result.return form
end
