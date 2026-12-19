open Persistence.Sqlite3
open Common
module Service = Core.Admin.Questions.Make (Context) (Stores)

let create =
  In.param Path.admin_form_questions @@ fun id ->
  In.language @@ fun language ->
  In.form
  @@ pipe
       ~invalid:
         (Invalid.load
            (fun ctx -> Forms.Service.get ctx id)
            (fun v s -> Page.Admin.Forms.view (Open (Asking, s)) v))
       (Wire.Form.Question.decode language)
       (fun ctx question -> Service.create ctx id question)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.question_added)
       (Path.link Path.admin_form id)

let update =
  In.param Path.admin_question @@ fun id ->
  In.language @@ fun language ->
  In.form
  @@ In.load (fun ctx -> Service.form ctx id)
  @@ fun owner ->
  pipe
    ~invalid:
      (Invalid.load
         (fun ctx -> Forms.Service.get ctx owner)
         (fun v s -> Page.Admin.Forms.view (Open (Revising id, s)) v))
    (fun fields ->
      Result.bind (Wire.Localised.pinned language fields)
        (fun (pinned, fields) ->
          Result.map
            (fun revision -> (pinned, revision))
            (Wire.Form.Question.revision pinned fields)))
    (fun ctx (pinned, revision) -> Service.update ctx pinned id revision)
  @@ fun revision req ->
  match revision with
  | Saved f ->
      Out.to_path
        ~notice:(fun l -> l.notice.saved)
        (Path.link Path.admin_form f)
        () req
  | Lossy { form; language; question; lost } ->
      Out.html (Page.Admin.Forms.lossy form language lost) question req

let move =
  In.param Path.admin_question_move @@ fun id ->
  In.form
  @@ pipe Wire.Form.move (fun ctx direction -> Service.move ctx id direction)
  @@ Out.to_route ~notice:(fun l -> l.notice.question_moved) Path.admin_form

let delete =
  In.param Path.admin_question_delete @@ fun id ->
  In.form
  @@ pipe (fun _ -> Ok id) Service.delete
  @@ Out.to_route ~notice:(fun l -> l.notice.question_removed) Path.admin_form
