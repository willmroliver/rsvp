let get route handler = Dream.get (Path.pattern route) handler
let post route handler = Dream.post (Path.pattern route) handler

let router =
  Dream.router
    (Handler.Resource.routes Handler.Admin.Events.page
    @ [
        Dream.get "/static/**" @@ Dream.static "static";
        get Path.stylesheet Handler.Site.stylesheet;
        get Path.home Handler.Site.home;
        post Path.theme Handler.Site.theme;
        get Path.rsvp Handler.Rsvp.get;
        post Path.rsvp Handler.Rsvp.post;
        get Path.profile Handler.Profile.show;
        post Path.profile_address Handler.Profile.readdress;
        post Path.profile_guest Handler.Profile.update;
        get Path.admin_households Handler.Admin.Households.list;
        post Path.admin_households Handler.Admin.Households.create;
        get Path.admin_household_new Handler.Admin.Households.new_;
        get Path.admin_household Handler.Admin.Households.show;
        post Path.admin_household Handler.Admin.Households.update;
        post Path.admin_household_delete Handler.Admin.Households.delete;
        post Path.admin_household_guests Handler.Admin.Households.join;
        post Path.admin_household_invitations Handler.Admin.Households.invite;
        post Path.admin_guest Handler.Admin.Guests.update;
        post Path.admin_guest_delete Handler.Admin.Guests.delete;
        get Path.admin_events Handler.Admin.Events.list;
        post Path.admin_events Handler.Admin.Events.create;
        get Path.admin_event_new Handler.Admin.Events.new_;
        get Path.admin_forms Handler.Admin.Forms.list;
        get Path.admin_form Handler.Admin.Forms.show;
        post Path.admin_form Handler.Admin.Forms.rename;
        post Path.admin_form_delete Handler.Admin.Forms.delete;
        post Path.admin_form_questions Handler.Admin.Forms.ask;
        post Path.admin_question Handler.Admin.Forms.revise;
        post Path.admin_question_delete Handler.Admin.Forms.unask;
        post Path.admin_question_move Handler.Admin.Forms.move;
        get Path.admin_responses Handler.Admin.Responses.overview;
        get Path.admin_answers Handler.Admin.Responses.answers;
        Dream.any "/**" Handler.Common.not_found;
      ])

let start () =
  let db_uri = Persistence.Sqlite3.Migrate.uri () in
  (match Lwt_main.run (Persistence.Sqlite3.Migrate.connect db_uri) with
  | Ok _ -> ()
  | Error e -> failwith e);
  let port =
    Option.value ~default:8080
      (Option.bind (Sys.getenv_opt "PORT") int_of_string_opt)
  in
  Dream.run ~interface:"0.0.0.0" ~port
  @@ Dream.logger
  @@ Dream.set_secret (Secret.load db_uri)
  @@ Dream.sql_pool db_uri @@ Dream.sql_sessions @@ Dream.flash @@ router
