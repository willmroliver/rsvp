let get route handler = Dream.get (Path.pattern route) handler
let post route handler = Dream.post (Path.pattern route) handler

let pages (config : Config.t) =
  Dream.scope "/"
    [ Dream.cookie_sessions; Dream.flash; Handler.Auth.identify config ]
    ([
       get Path.home (Handler.Site.home config);
       get Path.event_calendar (Handler.Site.event_calendar config);
       get Path.choose (Handler.Auth.select_user config);
       post Path.choose (Handler.Auth.choose config);
       get Path.auth_email (Handler.Auth.email config);
       get Path.auth_otp Handler.Auth.enter_otp;
       get Path.auth (Handler.Auth.sign_in config);
       post Path.auth_email (Handler.Auth.request_otp config);
       post Path.auth_otp (Handler.Auth.verify_otp config);
       post Path.theme Handler.Site.theme;
       post Path.language Handler.Site.language;
       get Path.responses Handler.Responses.show;
       post Path.responses (Handler.Responses.update config);
       get Path.welcome Handler.Welcome.show;
       post Path.welcome (Handler.Welcome.update config);
       post Path.welcome_contact (Handler.Welcome.contact config);
       get Path.welcome_calendar (Handler.Welcome.show_calendar config);
       get Path.profile Handler.Profile.show;
       post Path.profile_address Handler.Profile.update_address;
       post Path.profile_user Handler.Profile.update;
       get Path.answers Handler.Answers.show;
       post Path.answers (Handler.Answers.update config);
       get Path.albums Handler.Albums.list;
       get Path.album_view Handler.Albums.show;
       post Path.album_photos (Handler.Albums.share config);
       get Path.photo_view Handler.Photos.show;
       post Path.photo_view Handler.Photos.update;
       post Path.photo_delete (Handler.Photos.delete config);
       Dream.scope "/" []
         (Option.fold ~none:[]
            ~some:(fun webauthn ->
              [
                post Path.passkey_save (Handler.Passkeys.save config webauthn);
                post Path.passkey_sign_in
                  (Handler.Passkeys.sign_in config webauthn);
              ])
            config.passkeys);
       Dream.scope "/" [ Handler.Common.admin ]
         (Option.fold ~none:[]
            ~some:(fun webauthn ->
              [
                get Path.passkey (Handler.Admin.Passkeys.show webauthn);
                post Path.passkey
                  (Handler.Admin.Passkeys.create config webauthn);
                post Path.passkey_verify
                  (Handler.Admin.Passkeys.verify config webauthn);
              ])
            config.passkeys);
       Dream.scope "/"
         [ Handler.Common.admin ?passkeys:config.passkeys ]
         [
           get Path.admin_households Handler.Admin.Households.list;
           post Path.admin_households Handler.Admin.Households.create;
           get Path.admin_household_new Handler.Admin.Households.new_;
           post Path.admin_households_select Handler.Admin.Households.select;
           get Path.admin_household (Handler.Admin.Households.show config);
           post Path.admin_household (Handler.Admin.Households.update config);
           post Path.admin_household_delete Handler.Admin.Households.delete;
           post Path.admin_household_users (Handler.Admin.Users.create config);
           post Path.admin_household_invitations
             Handler.Admin.Invitations.create;
           post Path.admin_household_invitations_delete
             Handler.Admin.Invitations.delete;
           post Path.admin_invitations Handler.Admin.Invitations.create_chosen;
           post Path.admin_invitations_delete
             Handler.Admin.Invitations.delete_chosen;
           post Path.admin_household_tags Handler.Admin.User_tags.update;
           post Path.admin_user_tags Handler.Admin.User_tags.create_chosen;
           post Path.admin_user_tags_delete
             Handler.Admin.User_tags.delete_chosen;
           get Path.admin_tags Handler.Admin.Tags.list;
           post Path.admin_tags Handler.Admin.Tags.create;
           post Path.admin_tag Handler.Admin.Tags.update;
           post Path.admin_tag_delete Handler.Admin.Tags.delete;
           post Path.admin_household_links (Handler.Admin.Links.create config);
           post Path.admin_household_links_email
             (Handler.Admin.Links.email config);
           post Path.admin_link (Handler.Admin.Links.update config);
           post Path.admin_link_delete Handler.Admin.Links.delete;
           post Path.admin_user (Handler.Admin.Users.update config);
           post Path.admin_user_delete Handler.Admin.Users.delete;
           post Path.admin_user_promote Handler.Admin.Users.promote;
           post Path.admin_user_demote Handler.Admin.Users.demote;
           post Path.admin_user_sign_in_reset Handler.Admin.Passkeys.reset;
           get Path.admin_mails Handler.Admin.Mails.list;
           post Path.admin_mails Handler.Admin.Mails.create;
           get Path.admin_mail_new Handler.Admin.Mails.new_;
           get Path.admin_mail (Handler.Admin.Mails.show config);
           post Path.admin_mail (Handler.Admin.Mails.update config);
           post Path.admin_mail_delete Handler.Admin.Mails.delete;
           post Path.admin_mail_hook Handler.Admin.Mails.hook;
           get Path.admin_mail_send Handler.Admin.Mails.sending;
           post Path.admin_mail_send (Handler.Admin.Mails.send config);
           get Path.admin_preview Handler.Preview.show;
           post Path.admin_preview (Handler.Preview.update config);
           post Path.admin_preview_person Handler.Preview.person;
           get Path.admin_events Handler.Admin.Events.list;
           post Path.admin_events Handler.Admin.Events.create;
           get Path.admin_event_new Handler.Admin.Events.new_;
           get Path.admin_event Handler.Admin.Events.show;
           post Path.admin_event Handler.Admin.Events.update;
           post Path.admin_event_delete Handler.Admin.Events.delete;
           post Path.admin_event_forms Handler.Admin.Forms.create_for_event;
           get Path.admin_forms Handler.Admin.Forms.list;
           post Path.admin_forms Handler.Admin.Forms.create;
           get Path.admin_form_new Handler.Admin.Forms.new_;
           get Path.admin_form Handler.Admin.Forms.show;
           post Path.admin_form Handler.Admin.Forms.update;
           post Path.admin_form_delete Handler.Admin.Forms.delete;
           post Path.admin_form_questions Handler.Admin.Questions.create;
           post Path.admin_question Handler.Admin.Questions.update;
           post Path.admin_question_delete Handler.Admin.Questions.delete;
           post Path.admin_question_move Handler.Admin.Questions.move;
           get Path.admin_responses Handler.Admin.Responses.overview;
           get Path.admin_answers Handler.Admin.Responses.answers;
           get Path.admin_albums Handler.Admin.Albums.list;
           post Path.admin_albums Handler.Admin.Albums.create;
           get Path.admin_album_new Handler.Admin.Albums.new_;
           get Path.admin_album Handler.Admin.Albums.show;
           post Path.admin_album Handler.Admin.Albums.update;
           post Path.admin_album_delete Handler.Admin.Albums.delete;
           post Path.admin_album_photos (Handler.Admin.Albums.upload config);
           get Path.admin_album_choose Handler.Admin.Albums.choose;
           post Path.admin_album_chosen Handler.Admin.Albums.add;
           get Path.admin_photos Handler.Admin.Photos.list;
           post Path.admin_photos (Handler.Admin.Photos.create config);
           post Path.admin_photos_added Handler.Admin.Photos.added;
           get Path.admin_photo Handler.Admin.Photos.show;
           post Path.admin_photo Handler.Admin.Photos.update;
           post Path.admin_photo_delete (Handler.Admin.Photos.delete config);
           post Path.admin_photo_albums Handler.Admin.Photos.update_albums;
           post Path.admin_photo_users Handler.Admin.Photos.add_users;
           post Path.admin_photo_users_delete Handler.Admin.Photos.remove_users;
           get Path.admin_translations Handler.Admin.Translations.list;
           get Path.admin_translation (Handler.Admin.Translations.show config);
           post Path.admin_translation Handler.Admin.Translations.update;
           post Path.admin_translation_suggest
             (Handler.Admin.Translations.suggest config);
         ];
     ]
    @ [ Dream.any "/**" Handler.Common.not_found ])

let router config =
  Dream.router
    [
      get Path.health Handler.Site.health;
      get Path.calendar (Handler.Site.calendar config);
      get Path.static Handler.Site.static;
      get Path.original (Handler.Uploads.original config);
      get Path.favicon Handler.Site.favicon;
      get Path.mail_signature Handler.Site.mail_signature;
      get Path.stylesheet Handler.Site.stylesheet;
      get Path.sprite Handler.Site.sprite;
      pages config;
    ]

let start (config : Config.t) =
  (match
     Lwt_main.run
       (let open Lwt_result.Syntax in
        let* db = Persistence.Sqlite3.Migrate.connect config.db in
        Builtin.ensure db |> Lwt_result.map_error Port.Error.to_string)
   with
  | Ok () -> ()
  | Error e -> failwith e);
  Dream.run ~interface:"0.0.0.0" ~port:config.port
  @@ Dream.logger @@ Handler.Headers.protect
  @@ Dream.set_secret config.secret
  @@ Dream.sql_pool (Uri.to_string config.db)
  @@ router config
