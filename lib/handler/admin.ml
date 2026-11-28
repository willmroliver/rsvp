open Persistence.Sqlite3
open Common
module W = Wire

let listing = W.Common.Listing.decode

module Households = struct
  module Service =
    Core.Admin.Households (Context) (Db.Household.Repo) (Db.Invitation.Repo)
      (Db.Event.Repo)
      (Db.Profile)

  module Page = Page.Admin.Households

  let household id = Path.link Path.admin_household id
  let list = In.query @@ pipe listing Service.list @@ Out.html Page.list
  let new_ = Out.static (Page.create Entry.blank)

  let create =
    In.form
    @@ pipe ~invalid:(Invalid.page Page.create) W.Guest.decode Service.create
    @@ Out.to_route ~notice:"Guest added" Path.admin_household

  let show =
    In.param Path.admin_household
    @@ pipe Result.ok Service.get
    @@ Out.html (Page.view Viewing)

  let update =
    In.param Path.admin_household @@ fun id ->
    In.form
    @@ pipe
         ~invalid:
           (Invalid.load
              (fun ctx -> Service.get ctx id)
              (fun v s -> Page.view (Open (Settings, s)) v))
         W.Household.decode
         (fun ctx settings -> Service.update ctx id settings)
    @@ Out.to_path ~notice:"Saved" (household id)

  let join =
    In.param Path.admin_household_guests @@ fun id ->
    In.form
    @@ pipe
         ~invalid:
           (Invalid.load
              (fun ctx -> Service.get ctx id)
              (fun v s -> Page.view (Open (Joining, s)) v))
         W.Guest.decode
         (fun ctx guest -> Service.join ctx id guest)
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
end

module Guests = struct
  module Households = Households.Service

  module Service =
    Core.Admin.Guests (Context) (Db.Household.Repo) (Db.Guest.Repo) (Db.Profile)

  let view id state ctx =
    let open Lwt_result.Syntax in
    let* party = Households.of_guest ctx id in
    let+ v = Households.get ctx party in
    Page.Admin.Households.view (Open (Guest id, state)) v

  let update =
    In.param Path.admin_guest @@ fun id ->
    In.form @@ In.load Service.questions
    @@ fun questions ->
    pipe
      ~invalid:(fun fields errors ctx ->
        view id (Entry.invalid fields errors) ctx)
      (W.Rsvp.profile id questions)
      (fun ctx guest -> Service.update ctx id guest)
    @@ Out.to_route ~notice:"Saved" Path.admin_household

  let delete =
    In.param Path.admin_guest_delete @@ fun id ->
    In.form
    @@ pipe (fun _ -> Ok id) Service.remove
    @@ Out.redirect ~notice:"Guest removed" (function
      | Some party -> Path.link Path.admin_household party
      | None -> Path.link Path.admin_households ())
end

module Page_record = Page.Record

module Events = struct
  module Service = Core.Admin.Events (Context) (Db.Event.Repo) (Db.Form.Repo)
  module Page = Page.Admin.Events

  let event id = Path.link Path.admin_event id
  let list = In.unit @@ pipe Result.ok Service.list @@ Out.html Page.list
  let new_ = Out.static (Page.create Entry.blank)

  let create =
    In.form
    @@ pipe ~invalid:(Invalid.page Page.create) W.Event.decode Service.create
    @@ Out.to_route ~notice:"Event added" Path.admin_event

  let page : _ Resource.t =
    {
      route = Path.admin_event;
      title =
        (fun ((e : _ Domain.Event.event), _) -> Domain.Text.to_string e.title);
      load = Service.get;
      actions =
        [
          Link
            {
              label = "Responses";
              href =
                (fun id ->
                  Path.with_query (W.Answers.for_event id)
                    (Path.link Path.admin_responses ()));
            };
          Link
            {
              label = "Answers";
              href =
                (fun id ->
                  Path.with_query (W.Answers.for_event id)
                    (Path.link Path.admin_answers ()));
            };
          Delete
            {
              name = "delete";
              label = "Delete event";
              drops = Fun.const 0;
              run = Service.delete;
              next = Path.link Path.admin_events ();
              notice = "Event deleted";
            };
        ];
      blocks =
        [
          Edit
            {
              name = "edit";
              section = Page.event;
              get = fst;
              decode = Fun.const W.Event.decode;
              save = Service.update;
              notice = "Saved";
            };
          Group
            ( "Forms",
              [
                View (fun (_, forms) -> Page.forms forms);
                Create
                  {
                    name = "forms";
                    heading = "Add a form";
                    submit = "Add form";
                    inputs = Page_record.Form.inputs ~scope:"add";
                    decode = (fun id -> W.Form.decode ~owner:(Event id));
                    save = Service.add_form;
                    next = Path.link Path.admin_form;
                    notice = "Form added";
                  };
              ] );
        ];
    }
end

module Forms = struct
  module Service =
    Core.Admin.Forms (Context) (Db.Household.Repo) (Db.Event.Repo)
      (Db.Form.Repo)
      (Db.Question.Repo)
      (Db.Response.Repo)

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
    @@ Out.redirect ~notice:"Form deleted" (function
      | Domain.Form.Event e -> Path.link Path.admin_event e
      | Profile -> Path.link Path.admin_forms ())

  let ask =
    In.param Path.admin_form_questions @@ fun id ->
    In.form
    @@ pipe
         ~invalid:
           (Invalid.load
              (fun ctx -> Service.get ctx id)
              (fun v s -> Page.view (Open (Asking, s)) v))
         W.Question.decode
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
      W.Question.revision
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
  module Service =
    Core.Admin.Responses (Context) (Db.Household.Repo) (Db.Event.Repo)
      (Db.Form.Repo)
      (Db.Response.Repo)

  let overview =
    In.query
    @@ pipe W.Answers.by_event (fun ctx filter ->
        Service.overview ctx () |> Lwt_result.map (fun s -> (s, filter)))
    @@ Out.html Page.Admin.Responses.view

  let answers =
    In.query
    @@ pipe W.Answers.decode (fun ctx (selection : W.Answers.t) ->
        Service.answers ctx selection.scope
        |> Lwt_result.map (fun x -> (x, selection)))
    @@ Out.html (fun (x, selection) -> Page.Admin.Answers.view x selection)
end
