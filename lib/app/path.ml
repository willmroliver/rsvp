include Platform.Http.Route

let static = static Static.digest

let household =
  id_param ~to_int:Domain.Household.id_to_int ~of_int:(fun i ->
      Domain.Household.Id i)

let user =
  id_param ~to_int:Domain.User.id_to_int ~of_int:(fun i -> Domain.User.Id i)

let event =
  id_param ~to_int:Domain.Event.id_to_int ~of_int:(fun i -> Domain.Event.Id i)

let question =
  id_param ~to_int:Domain.Form.Question.id_to_int ~of_int:(fun i ->
      Domain.Form.Question.Id i)

let form =
  id_param ~to_int:Domain.Form.id_to_int ~of_int:(fun i -> Domain.Form.Id i)

let text =
  id_param ~to_int:Domain.Localised.id_to_int ~of_int:(fun i ->
      Domain.Localised.Id i)

let auth_link =
  id_param ~to_int:Domain.Auth.id_to_int ~of_int:(fun i -> Domain.Auth.Id i)

let photo =
  id_param ~to_int:Domain.Photo.id_to_int ~of_int:(fun i -> Domain.Photo.Id i)

let album =
  id_param ~to_int:Domain.Photo.Album.id_to_int ~of_int:(fun i ->
      Domain.Photo.Album.Id i)

let mail =
  id_param ~to_int:Domain.Mail.id_to_int ~of_int:(fun i -> Domain.Mail.Id i)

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
  Param { before = [ "auth" ]; after = []; print = Fun.id; read = Option.some }

let auth_email = Static [ "auth"; "email" ]
let auth_code = Static [ "auth"; "code" ]
let welcome_contact = Static [ "welcome"; "contact" ]

let stylesheet =
  Param
    { before = [ "assets" ]; after = []; print = Fun.id; read = Option.some }

let original =
  Param
    {
      before = [ "originals" ];
      after = [];
      print = Wire.Photo.name;
      read = Wire.Photo.of_name;
    }

let health = Static [ "health" ]
let favicon = Static [ "favicon.ico" ]
let mail_signature = Static [ "mail"; "signature.png" ]

let calendar =
  let suffix = ".ics" in
  Param
    {
      before = [ "calendar" ];
      after = [];
      print = (fun token -> token ^ suffix);
      read = Filename.chop_suffix_opt ~suffix;
    }

let event_calendar = event [ "events" ] [ "calendar.ics" ]
let households = [ "admin"; "households" ]
let events = [ "admin"; "events" ]
let admin_households = Static households
let admin_household_new = Static (households @ [ "new" ])
let admin_household = household households []
let admin_household_delete = household households [ "delete" ]
let admin_household_users = household households [ "users" ]
let admin_household_invitations = household households [ "invitations" ]
let admin_household_links = household households [ "links" ]
let admin_household_links_email = household households [ "links"; "email" ]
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
