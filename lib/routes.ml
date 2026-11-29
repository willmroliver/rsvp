let get route handler = Dream.get (Path.pattern route) handler
let post route handler = Dream.post (Path.pattern route) handler

let pages config =
  Dream.scope "/"
    [ Dream.sql_sessions; Dream.flash; Handler.Common.identify config ]
    ([
       get Path.home Handler.Site.home;
       get Path.choose Handler.Auth.people;
       post Path.choose (Handler.Auth.choose config);
       get Path.auth (Handler.Auth.sign_in config);
       post Path.theme Handler.Site.theme;
       get Path.rsvp Handler.Rsvp.get;
       post Path.rsvp Handler.Rsvp.post;
       get Path.welcome Handler.Welcome.get;
       post Path.welcome Handler.Welcome.post;
       get Path.profile Handler.Profile.show;
       post Path.profile_address Handler.Profile.readdress;
       post Path.profile_user Handler.Profile.update;
       Dream.scope "/" [ Handler.Common.admin ]
         [
           get Path.admin_households Handler.Admin.Households.list;
           post Path.admin_households Handler.Admin.Households.create;
           get Path.admin_household_new Handler.Admin.Households.new_;
           get Path.admin_household (Handler.Admin.Households.show config);
           post Path.admin_household (Handler.Admin.Households.update config);
           post Path.admin_household_delete Handler.Admin.Households.delete;
           post Path.admin_household_users
             (Handler.Admin.Households.join config);
           post Path.admin_household_invitations Handler.Admin.Households.invite;
           post Path.admin_household_links
             (Handler.Admin.Households.link config);
           post Path.admin_link (Handler.Admin.Households.relink config);
           post Path.admin_link_delete Handler.Admin.Households.unlink;
           post Path.admin_user (Handler.Admin.Users.update config);
           post Path.admin_user_delete Handler.Admin.Users.delete;
           get Path.admin_events Handler.Admin.Events.list;
           post Path.admin_events Handler.Admin.Events.create;
           get Path.admin_event_new Handler.Admin.Events.new_;
           get Path.admin_event Handler.Admin.Events.show;
           post Path.admin_event Handler.Admin.Events.update;
           post Path.admin_event_delete Handler.Admin.Events.delete;
           post Path.admin_event_forms Handler.Admin.Events.add_form;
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
         ];
     ]
    @ [ Dream.any "/**" Handler.Common.not_found ])

let router config =
  Dream.router
    [
      get Path.health Handler.Site.health;
      get Path.static Handler.Site.static;
      get Path.stylesheet Handler.Site.stylesheet;
      pages config;
    ]

let start (config : Config.t) =
  (match Lwt_main.run (Persistence.Sqlite3.Migrate.connect config.db) with
  | Ok _ -> ()
  | Error e -> failwith e);
  Dream.run ~interface:"0.0.0.0" ~port:config.port
  @@ Dream.logger
  @@ Dream.set_secret config.secret
  @@ Dream.sql_pool (Uri.to_string config.db)
  @@ router config
