open Persistence.Sqlite3
open Common
module Service = Core.Admin.Questions.Make (Context) (Stores)

let edited load page continue fields req =
  match Wire.Form.Question.edited fields with
  | Error errors -> respond req (Invalid errors)
  | Ok None -> continue fields req
  | Ok (Some fields) -> (
      match%lwt sql req load with
      | Ok v -> render req (page v (Entry.of_values fields))
      | Error e -> respond req (Failed e))

let create =
  In.admin @@ fun access ->
  In.param Path.admin_form_questions @@ fun id ->
  In.language @@ fun language ->
  let load ctx = Forms.Service.get ctx ~access id
  and page v s = Page.Admin.Forms.view (Open (Asking, s)) v in
  In.form @@ edited load page
  @@ pipe ~invalid:(Invalid.load load page) (Wire.Form.Question.decode language)
       (fun ctx question -> Service.create ctx ~access id question)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.question_added)
       (Path.link Path.admin_form id)

let update =
  In.admin @@ fun access ->
  In.param Path.admin_question @@ fun id ->
  In.language @@ fun language ->
  In.form
  @@ In.load (fun ctx -> Service.form ctx ~access id)
  @@ fun owner ->
  let load ctx = Forms.Service.get ctx ~access owner
  and page v s = Page.Admin.Forms.view (Open (Revising id, s)) v in
  edited load page
  @@ pipe ~invalid:(Invalid.load load page)
       (fun fields ->
         Result.bind (Wire.Localised.pinned language fields)
           (fun (pinned, fields) ->
             Result.map
               (fun revision -> (pinned, revision))
               (Wire.Form.Question.revision pinned fields)))
       (fun ctx (pinned, revision) ->
         Service.update ctx ~access pinned id revision)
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
  In.admin @@ fun access ->
  In.param Path.admin_question_move @@ fun id ->
  In.form
  @@ pipe Wire.Form.move (fun ctx direction ->
      Service.move ctx ~access id direction)
  @@ Out.to_route ~notice:(fun l -> l.notice.question_moved) Path.admin_form

let delete =
  In.admin @@ fun access ->
  In.param Path.admin_question_delete @@ fun id ->
  In.form
  @@ pipe (fun _ -> Ok id) (Service.delete ~access)
  @@ Out.to_route ~notice:(fun l -> l.notice.question_removed) Path.admin_form
