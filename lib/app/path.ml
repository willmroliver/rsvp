include Platform.Http.Route

let static = static Static.digest
let household = param Wire.Household.id_codec
let user = param Wire.User.id_codec
let event = param Wire.Event.id_codec
let question = param Wire.Form.Question.id_codec
let form = param Wire.Form.id_codec
let text = param Wire.Localised.id_codec
let auth_link = param Wire.Auth.id_codec
let photo = param Wire.Photo.id_codec
let album = param Wire.Photo.Album.id_codec
let mail = param Wire.Mail.id_codec
let tag = param Wire.Tag.id_codec
let home = Static []
let responses = Static [ "rsvp" ]
let welcome = Static [ "welcome" ]
let welcome_calendar = Static [ "welcome"; "calendar" ]
let profile = Static [ "details" ]
let profile_address = Static [ "details"; "address" ]
let profile_user = user [ "details"; "users" ] []
let answers = form [ "forms" ] []
let theme = Static [ "theme" ]
let language = Static [ "language" ]
let choose = Static [ "auth" ]
let passkey = Static [ "passkey" ]
let passkey_verify = Static [ "passkey"; "verify" ]
let passkey_save = Static [ "passkey"; "save" ]
let passkey_sign_in = Static [ "passkey"; "sign-in" ]

let auth =
  Param { before = [ "auth" ]; after = []; codec = Encoding.Codec.identity }

let auth_email = Static [ "auth"; "email" ]
let auth_otp = Static [ "auth"; "otp" ]
let welcome_contact = Static [ "welcome"; "contact" ]

let stylesheet =
  Param { before = [ "assets" ]; after = []; codec = Encoding.Codec.identity }

let original =
  Param { before = [ "originals" ]; after = []; codec = Wire.Photo.file_codec }

let health = Static [ "health" ]
let favicon = Static [ "favicon.ico" ]
let mail_signature = Static [ "mail"; "signature.png" ]

let calendar =
  let suffix = ".ics" in
  Param
    {
      before = [ "calendar" ];
      after = [];
      codec =
        {
          encode = (fun token -> token ^ suffix);
          decode =
            (fun s ->
              Option.to_result ~none:("not a calendar: " ^ s)
                (Filename.chop_suffix_opt ~suffix s));
        };
    }

let event_calendar = event [ "events" ] [ "calendar.ics" ]
let households = [ "admin"; "households" ]
let events = [ "admin"; "events" ]
let admin_households = Static households
let admin_household_new = Static (households @ [ "new" ])
let admin_households_select = Static (households @ [ "select" ])
let admin_household = household households []
let admin_household_delete = household households [ "delete" ]
let admin_household_users = household households [ "users" ]
let admin_household_invitations = household households [ "invitations" ]

let admin_household_invitations_delete =
  household households [ "invitations"; "delete" ]

let admin_household_tags = household households [ "tags" ]
let admin_household_links = household households [ "links" ]
let admin_household_links_email = household households [ "links"; "email" ]
let invitations = [ "admin"; "invitations" ]
let admin_invitations = Static invitations
let admin_invitations_delete = Static (invitations @ [ "delete" ])
let user_tags = [ "admin"; "user-tags" ]
let admin_user_tags = Static user_tags
let admin_user_tags_delete = Static (user_tags @ [ "delete" ])
let tags = [ "admin"; "tags" ]
let admin_tags = Static tags
let admin_tag = tag tags []
let admin_tag_delete = tag tags [ "delete" ]
let admin_link = auth_link [ "admin"; "links" ] []
let admin_link_delete = auth_link [ "admin"; "links" ] [ "delete" ]
let admin_user = user [ "admin"; "users" ] []
let admin_user_delete = user [ "admin"; "users" ] [ "delete" ]
let admin_user_promote = user [ "admin"; "users" ] [ "promote" ]
let admin_user_demote = user [ "admin"; "users" ] [ "demote" ]
let admin_user_sign_in_reset = user [ "admin"; "users" ] [ "sign-in"; "reset" ]
let mails = [ "admin"; "mails" ]
let admin_mails = Static mails
let admin_mail_new = Static (mails @ [ "new" ])
let admin_mail = mail mails []
let admin_mail_delete = mail mails [ "delete" ]
let admin_mail_hook = mail mails [ "hook" ]
let admin_mail_send = mail mails [ "send" ]
let admin_preview = Static [ "admin"; "preview" ]
let admin_preview_person = Static [ "admin"; "preview"; "person" ]
let admin_events = Static events
let admin_event_new = Static (events @ [ "new" ])
let admin_event = event events []
let admin_event_delete = event events [ "delete" ]
let admin_event_forms = event events [ "forms" ]
let forms = [ "admin"; "forms" ]
let admin_forms = Static forms
let admin_form_new = Static (forms @ [ "new" ])
let admin_form = form forms []
let admin_form_delete = form forms [ "delete" ]
let admin_form_questions = form forms [ "questions" ]
let admin_question = question [ "admin"; "questions" ] []
let admin_question_delete = question [ "admin"; "questions" ] [ "delete" ]
let admin_question_move = question [ "admin"; "questions" ] [ "move" ]
let admin_responses = Static [ "admin"; "responses" ]
let admin_answers = Static [ "admin"; "answers" ]
let translations = [ "admin"; "translations" ]
let admin_translations = Static translations
let admin_translation = text translations []
let admin_translation_suggest = text translations [ "suggest" ]
let photos = [ "admin"; "photos" ]
let admin_photos = Static photos
let admin_photo = photo photos []
let admin_photo_delete = photo photos [ "delete" ]
let admin_photo_albums = photo photos [ "albums" ]
let admin_photo_users = photo photos [ "users" ]
let admin_photo_users_delete = photo photos [ "users"; "delete" ]
let admin_photos_added = Static (photos @ [ "added" ])
let albums = Static [ "albums" ]
let album_view = album [ "albums" ] []
let album_photos = album [ "albums" ] [ "photos" ]
let photo_view = photo [ "photos" ] []
let photo_delete = photo [ "photos" ] [ "delete" ]
let admin_album_list = [ "admin"; "albums" ]
let admin_albums = Static admin_album_list
let admin_album_new = Static (admin_album_list @ [ "new" ])
let admin_album = album admin_album_list []
let admin_album_delete = album admin_album_list [ "delete" ]
let admin_album_photos = album admin_album_list [ "photos" ]
let admin_album_chosen = album admin_album_list [ "chosen" ]
let admin_album_choose = album admin_album_list [ "choose" ]
