open Persistence.Sqlite3
open Common
module W = Wire

let listing = Platform.Service.Listing.decode

module Households = struct
  module Service = Core.Admin.Households (Context) (Stores)
  module Page = Page.Admin.Households

  let household id = Path.link Path.admin_household id
  let view config = Page.view (sign_in config)
  let list = In.query @@ pipe listing Service.list @@ Out.html Page.list
  let new_ = Out.static (Page.create Entry.blank)

  let create =
    In.form
    @@ pipe ~invalid:(Invalid.page Page.create) W.User.decode Service.create
    @@ Out.to_route ~notice:"Guest added" Path.admin_household

  let show config =
    In.param Path.admin_household
    @@ pipe Result.ok Service.get
    @@ Out.html (view config Viewing)

  let update config =
    In.param Path.admin_household @@ fun id ->
    In.form
    @@ pipe
         ~invalid:
           (Invalid.load
              (fun ctx -> Service.get ctx id)
              (fun v s -> view config (Open (Settings, s)) v))
         W.Household.decode
         (fun ctx settings -> Service.update ctx id settings)
    @@ Out.to_path ~notice:"Saved" (household id)

  let join config =
    In.param Path.admin_household_users @@ fun id ->
    In.form
    @@ pipe
         ~invalid:
           (Invalid.load
              (fun ctx -> Service.get ctx id)
              (fun v s -> view config (Open (Joining, s)) v))
         W.User.decode
         (fun ctx user -> Service.join ctx id user)
    @@ Out.to_path ~notice:"Added to household" (household id)

  let invite =
    In.param Path.admin_household_invitations @@ fun id ->
    In.form
    @@ pipe W.Household.decode_invited (fun ctx events ->
        Service.invite ctx id events)
    @@ Out.to_path ~notice:"Invitations saved" (household id)

  let delete =
    In.param Path.admin_household_delete @@ fun id ->
    In.form
    @@ pipe (fun _ -> Ok id) Service.delete
    @@ Out.to_path ~notice:"Household deleted"
         (Path.link Path.admin_households ())

  let link config =
    In.param Path.admin_household_links @@ fun id ->
    In.form
    @@ pipe
         ~invalid:
           (Invalid.load
              (fun ctx -> Service.get ctx id)
              (fun v s -> view config (Open (New_link, s)) v))
         W.Auth.decode
         (fun ctx users -> Service.link ctx id users)
    @@ Out.to_path ~notice:"Link created" (household id)

  let relink config =
    In.param Path.admin_link @@ fun id ->
    In.form
    @@ In.load (fun ctx -> Service.household_of_link ctx id)
    @@ fun owner ->
    pipe
      ~invalid:
        (Invalid.load
           (fun ctx -> Service.get ctx owner)
           (fun v s -> view config (Open (Link id, s)) v))
      W.Auth.decode
      (fun ctx users -> Service.relink ctx id users)
    @@ Out.redirect ~notice:"Saved" household

  let unlink =
    In.param Path.admin_link_delete @@ fun id ->
    In.form
    @@ pipe (fun _ -> Ok id) Service.unlink
    @@ Out.redirect ~notice:"Link deleted" household
end

module Users = struct
  module Households = Households.Service
  module Service = Core.Admin.Users (Context) (Stores)

  let view config id state ctx =
    let open Lwt_result.Syntax in
    let* party = Households.of_user ctx id in
    let+ v = Households.get ctx party in
    Page.Admin.Households.view (sign_in config) (Open (User id, state)) v

  let update config =
    In.param Path.admin_user @@ fun id ->
    In.form @@ In.load Service.questions
    @@ fun questions ->
    pipe
      ~invalid:(fun fields errors ctx ->
        view config id (Entry.invalid fields errors) ctx)
      (W.Form.Answer.profile id questions)
      (fun ctx user -> Service.update ctx id user)
    @@ Out.to_route ~notice:"Saved" Path.admin_household

  let delete =
    In.param Path.admin_user_delete @@ fun id ->
    In.form
    @@ pipe (fun _ -> Ok id) Service.remove
    @@ Out.redirect ~notice:"Guest removed" (function
      | Some party -> Path.link Path.admin_household party
      | None -> Path.link Path.admin_households ())
end

module Events = struct
  module Service = Core.Admin.Events (Context) (Stores)
  module Page = Page.Admin.Events

  let event id = Path.link Path.admin_event id
  let list = In.unit @@ pipe Result.ok Service.list @@ Out.html Page.list
  let new_ = Out.static (Page.create Entry.blank)

  let create =
    In.form
    @@ pipe ~invalid:(Invalid.page Page.create) W.Event.decode Service.create
    @@ Out.to_route ~notice:"Event added" Path.admin_event

  let show =
    In.param Path.admin_event @@ pipe Result.ok Service.get
    @@ Out.html (Page.view Viewing)

  let update =
    In.param Path.admin_event @@ fun id ->
    In.form
    @@ pipe
         ~invalid:
           (Invalid.load
              (fun ctx -> Service.get ctx id)
              (fun v s -> Page.view (Open (Editing, s)) v))
         W.Event.decode
         (fun ctx event -> Service.update ctx id event)
    @@ Out.to_path ~notice:"Saved" (event id)

  let delete =
    In.param Path.admin_event_delete @@ fun id ->
    In.form
    @@ pipe (fun _ -> Ok id) Service.delete
    @@ Out.to_path ~notice:"Event deleted" (Path.link Path.admin_events ())

  let add_form =
    In.param Path.admin_event_forms @@ fun id ->
    In.form
    @@ pipe
         ~invalid:
           (Invalid.load
              (fun ctx -> Service.get ctx id)
              (fun v s -> Page.view (Open (Adding, s)) v))
         W.Form.decode
         (fun ctx form -> Service.add_form ctx id form)
    @@ Out.redirect ~notice:"Form added" (Path.link Path.admin_form)
end

module Forms = struct
  module Service = Core.Admin.Forms (Context) (Stores)
  module Page = Page.Admin.Forms

  let form id = Path.link Path.admin_form id
  let list = In.unit @@ pipe Result.ok Service.list @@ Out.html Page.list

  let show =
    In.param Path.admin_form @@ pipe Result.ok Service.get
    @@ Out.html (Page.view Viewing)

  let rename =
    In.param Path.admin_form @@ fun id ->
    In.form
    @@ pipe
         ~invalid:
           (Invalid.load
              (fun ctx -> Service.get ctx id)
              (fun v s -> Page.view (Open (Renaming, s)) v))
         W.Form.title
         (fun ctx title -> Service.rename ctx id title)
    @@ Out.to_path ~notice:"Saved" (form id)

  let delete =
    In.param Path.admin_form_delete @@ fun id ->
    In.form
    @@ pipe (fun _ -> Ok id) Service.delete
    @@ Out.redirect ~notice:"Form deleted"
         (Option.fold
            ~none:(Path.link Path.admin_forms ())
            ~some:(Path.link Path.admin_event))

  let ask =
    In.param Path.admin_form_questions @@ fun id ->
    In.form
    @@ pipe
         ~invalid:
           (Invalid.load
              (fun ctx -> Service.get ctx id)
              (fun v s -> Page.view (Open (Asking, s)) v))
         W.Form.Question.decode
         (fun ctx question -> Service.ask ctx id question)
    @@ Out.to_path ~notice:"Question added" (form id)

  let revise =
    In.param Path.admin_question @@ fun id ->
    In.form
    @@ In.load (fun ctx -> Service.form_of ctx id)
    @@ fun owner ->
    pipe
      ~invalid:
        (Invalid.load
           (fun ctx -> Service.get ctx owner)
           (fun v s -> Page.view (Open (Revising id, s)) v))
      W.Form.Question.revision
      (fun ctx revision -> Service.revise ctx id revision)
    @@ fun revision req ->
    match revision with
    | Saved f -> Out.to_path ~notice:"Saved" (form f) () req
    | Lossy { form; question; lost } ->
        Out.html (Page.lossy form lost) question req

  let move =
    In.param Path.admin_question_move @@ fun id ->
    In.form
    @@ pipe W.Form.move (fun ctx direction -> Service.move ctx id direction)
    @@ Out.redirect ~notice:"Question moved" form

  let unask =
    In.param Path.admin_question_delete @@ fun id ->
    In.form
    @@ pipe (fun _ -> Ok id) Service.unask
    @@ Out.redirect ~notice:"Question removed" form
end

module Responses = struct
  module Service = Core.Admin.Responses (Context) (Stores)

  let overview =
    In.query
    @@ pipe W.Selection.by_event (fun ctx filter ->
        Service.overview ctx () |> Lwt_result.map (fun s -> (s, filter)))
    @@ Out.html Page.Admin.Responses.view

  let answers =
    In.query
    @@ pipe W.Selection.decode (fun ctx -> function
      | Some (selection : W.Selection.t) ->
          Service.answers ctx selection.scope
          |> Lwt_result.map (fun x -> Some (x, selection))
      | None -> Lwt_result.return None)
    @@ function
    | Some (x, selection) -> Out.html (Page.Admin.Answers.view x) selection
    | None -> Out.to_route Path.admin_responses ()
end
