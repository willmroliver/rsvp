open Persistence.Sqlite3
open Common

let household id = Path.link Path.admin_household id
let event id = Path.link Path.admin_event id
let form id = Path.link Path.admin_form id
let view config = Page.Admin.Households.view (sign_in config)

module Households = struct
  module Service = Core.Admin.Households (Context) (Stores)

  let list =
    In.query
    @@ pipe Platform.Service.Listing.decode Service.list
    @@ Out.html Page.Admin.Households.list

  let new_ =
    Out.static
      (Page.Admin.Households.create (Entry.of_values Wire.User.defaults))

  let create =
    In.form
    @@ pipe
         ~invalid:(Invalid.page Page.Admin.Households.create)
         Wire.User.decode Service.create
    @@ Out.to_route ~notice:(fun l -> l.notice.guest_added) Path.admin_household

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
         Wire.Household.decode
         (fun ctx settings -> Service.update ctx id settings)
    @@ Out.to_path ~notice:(fun l -> l.notice.saved) (household id)

  let delete =
    In.param Path.admin_household_delete @@ fun id ->
    In.form
    @@ pipe (fun _ -> Ok id) Service.delete
    @@ Out.to_path
         ~notice:(fun l -> l.notice.household_deleted)
         (Path.link Path.admin_households ())
end

module Invitations = struct
  module Service = Core.Admin.Invitations (Context) (Stores)

  let update =
    In.param Path.admin_household_invitations @@ fun id ->
    In.form
    @@ pipe Wire.Household.decode_invited (fun ctx events ->
        Service.update ctx id events)
    @@ Out.to_path ~notice:(fun l -> l.notice.invitations_saved) (household id)
end

module Users = struct
  module Service = Core.Admin.Users (Context) (Stores)

  let user config id state ctx =
    let open Lwt_result.Syntax in
    let* h = Households.Service.of_user ctx id in
    let+ v = Households.Service.get ctx h in
    view config (Open (User id, state)) v

  let create config =
    In.param Path.admin_household_users @@ fun id ->
    In.form
    @@ pipe
         ~invalid:
           (Invalid.load
              (fun ctx -> Households.Service.get ctx id)
              (fun v s -> view config (Open (Joining, s)) v))
         Wire.User.decode
         (fun ctx user -> Service.create ctx id user)
    @@ Out.to_path ~notice:(fun l -> l.notice.household_joined) (household id)

  let update config =
    In.param Path.admin_user @@ fun id ->
    In.form @@ In.load Service.questions
    @@ fun questions ->
    pipe
      ~invalid:(fun fields errors ctx ->
        user config id (Entry.invalid fields errors) ctx)
      (Wire.Form.Answer.profile id questions)
      (fun ctx user -> Service.update ctx id user)
    @@ Out.to_route ~notice:(fun l -> l.notice.saved) Path.admin_household

  let promote =
    In.param Path.admin_user_promote @@ fun id ->
    In.form
    @@ pipe (fun _ -> Ok id) Service.promote
    @@ Out.to_route ~notice:(fun l -> l.notice.promoted) Path.admin_household

  let demote =
    In.session @@ fun s ->
    In.param Path.admin_user_demote @@ fun id ->
    In.form
    @@ pipe (fun _ -> Ok id) (fun ctx id -> Service.demote ctx ~by:s.user.id id)
    @@ Out.to_route ~notice:(fun l -> l.notice.demoted) Path.admin_household

  let delete =
    In.param Path.admin_user_delete @@ fun id ->
    In.form
    @@ pipe (fun _ -> Ok id) Service.delete
    @@ Out.redirect
         ~notice:(fun l -> l.notice.guest_removed)
         (function
           | Some h -> household h | None -> Path.link Path.admin_households ())
end

module Links = struct
  module Service = Core.Admin.Links (Context) (Stores)

  let create config =
    In.param Path.admin_household_links @@ fun id ->
    In.form
    @@ pipe
         ~invalid:
           (Invalid.load
              (fun ctx -> Households.Service.get ctx id)
              (fun v s -> view config (Open (New_link, s)) v))
         Wire.Auth.decode
         (fun ctx users -> Service.create ctx id users)
    @@ Out.to_path ~notice:(fun l -> l.notice.link_created) (household id)

  let update config =
    In.param Path.admin_link @@ fun id ->
    In.form
    @@ In.load (fun ctx -> Service.get ctx id)
    @@ fun link ->
    pipe
      ~invalid:
        (Invalid.load
           (fun ctx -> Households.Service.get ctx link.household)
           (fun v s -> view config (Open (Link id, s)) v))
      Wire.Auth.decode
      (fun ctx users -> Service.update ctx id users)
    @@ Out.redirect ~notice:(fun l -> l.notice.saved) household

  let email config =
    In.param Path.admin_household_links_email @@ fun id ->
    In.form
    @@ pipe
         (fun _ -> Ok id)
         (fun ctx id ->
           let open Lwt_result.Syntax in
           let* v = Households.Service.get ctx id in
           let addressed, unaddressed =
             List.partition_map
               (fun ((u : _ Domain.User.t), l) ->
                 match u.email with
                 | Some e -> Either.Left (u, e, l)
                 | None -> Either.Right u)
               (List.concat_map
                  (fun (l : link) ->
                    List.map
                      (fun u -> (u, l))
                      (Platform.Proof.Lists.to_list l.users))
                  v.links)
           in
           let* letter = Mails.of_hook ctx Invited in
           let+ recipients = Mails.recipients ctx addressed in
           (v, letter, recipients, unaddressed))
    @@ fun (v, letter, recipients, unaddressed) req ->
    let%lwt results = Lwt_list.map_s (send config letter) recipients in
    let sent, failed =
      List.partition_map
        (function Ok () -> Either.Left () | Error u -> Either.Right u)
        results
    in
    let skipped say users =
      Option.map
        (fun users (l : Lang.t) ->
          say l ~names:(Page.Record.Household.names users))
        (Platform.Proof.Lists.of_list users)
    in
    List.iter (Out.notice req)
      [
        Some (fun l -> l.notice.links_emailed ~count:(List.length sent));
        skipped (fun l -> l.notice.no_address) unaddressed;
        skipped
          (fun l -> l.notice.no_link)
          (Domain.Auth.unlinked v.profile.household v.links);
        skipped (fun l -> l.notice.not_emailed) failed;
      ];
    Out.to_path (household id) () req

  let delete =
    In.param Path.admin_link_delete @@ fun id ->
    In.form
    @@ pipe (fun _ -> Ok id) Service.delete
    @@ Out.redirect ~notice:(fun l -> l.notice.link_deleted) household
end

module Passkeys = struct
  module Service = Core.Admin.Passkeys (Context) (Stores)

  let challenge = "passkey"

  let show webauthn =
    In.session @@ fun s ->
    In.unit
    @@ pipe Result.ok (fun ctx () -> Service.list ctx s.user.id)
    @@ fun passkeys req ->
    let encoded = Dream.to_base64url (Dream.random 32) in
    let%lwt () = Dream.set_session_field req challenge encoded in
    Out.html
      (Page.Admin.Passkeys.view ~rp:(Webauthn.rpid webauthn) ~challenge:encoded
         s.user)
      (List.map
         (fun (p : _ Domain.Passkey.t) -> Dream.to_base64url p.credential)
         passkeys)
      req

  let challenged pipeline =
    In.source
      (fun req ->
        let found = Dream.session_field req challenge in
        let%lwt () = Dream.drop_session_field req challenge in
        Option.bind found Dream.from_base64url
        |> Fun.flip Option.bind Webauthn.challenge_of_string
        |> Option.to_result ~none:Stale
        |> Lwt.return)
      pipeline

  let decode ceremony fields =
    let name = Page.Admin.Passkeys.response in
    Result.bind
      (Platform.Encoding.Field.one Platform.Encoding.Codec.identity fields name)
      (fun r ->
        Result.map_error (fun m -> Wire_error.one name (Invalid m)) (ceremony r))

  let enter config notice (s : session) id req =
    Out.notice req (Some notice);
    Auth.enter config ~user:(s.user, Some id)
      (Path.link Path.admin_households ())
      s.link req

  let create config webauthn =
    In.session @@ fun s ->
    challenged @@ fun c ->
    In.form
    @@ pipe
         (decode (Platform.Auth.Passkey.register webauthn c))
         (fun ctx (credential, key, counter) ->
           Service.create ctx s.key
             { id = (); user = s.user.id; credential; key; counter })
    @@ enter config (fun l -> l.notice.passkey_registered) s

  let verify config webauthn =
    In.session @@ fun s ->
    challenged @@ fun c ->
    In.form
    @@ In.load (fun ctx -> Service.list ctx s.user.id)
    @@ fun passkeys ->
    pipe
      (decode
         (Platform.Auth.Passkey.verify webauthn c
            (List.map
               (fun (p : _ Domain.Passkey.t) -> (p, p.key, p.counter))
               passkeys)))
      (fun ctx ((p : _ Domain.Passkey.t), counter) ->
        Service.update ctx { p with counter })
    @@ enter config (fun l -> l.notice.passkey_verified) s

  let delete =
    In.session @@ fun s ->
    In.param Path.admin_user_passkeys_delete @@ fun id ->
    In.form
    @@ pipe (fun _ -> Ok id) (fun ctx id -> Service.delete ctx ~by:s.user.id id)
    @@ Out.to_route
         ~notice:(fun l -> l.notice.passkeys_deleted)
         Path.admin_household
end

module Events = struct
  module Service = Core.Admin.Events (Context) (Stores)

  let list =
    In.unit @@ pipe Result.ok Service.list @@ Out.html Page.Admin.Events.list

  let new_ = Out.static (Page.Admin.Events.create Entry.blank)

  let create =
    In.language @@ fun language ->
    In.form
    @@ pipe
         ~invalid:(Invalid.page Page.Admin.Events.create)
         (Wire.Event.decode language)
         Service.create
    @@ Out.to_route ~notice:(fun l -> l.notice.event_added) Path.admin_event

  let show =
    In.param Path.admin_event @@ pipe Result.ok Service.get
    @@ Out.html (Page.Admin.Events.view Viewing)

  let update =
    In.param Path.admin_event @@ fun id ->
    In.language @@ fun language ->
    In.form
    @@ pipe
         ~invalid:
           (Invalid.load
              (fun ctx -> Service.get ctx id)
              (fun v s -> Page.Admin.Events.view (Open (Editing, s)) v))
         (Wire.Event.decode language)
         (fun ctx e -> Service.update ctx language id e)
    @@ Out.to_path ~notice:(fun l -> l.notice.saved) (event id)

  let delete =
    In.param Path.admin_event_delete @@ fun id ->
    In.form
    @@ pipe (fun _ -> Ok id) Service.delete
    @@ Out.to_path
         ~notice:(fun l -> l.notice.event_deleted)
         (Path.link Path.admin_events ())
end

module Mails = struct
  module Service = Core.Mails.Make (Context) (Stores)

  let ids events = List.map (fun (e : _ Domain.Event.t) -> e.id) events

  let blank =
    Domain.Mail.Col
      (Platform.Proof.Lists.make Wire.Mail.blank [ Domain.Mail.Invite ])

  let framed handler req =
    let%lwt res = handler req in
    let name, value =
      security [ ("style-src", [ "'self'"; "'unsafe-inline'" ]) ]
    in
    Dream.set_header res name value;
    Lwt.return res

  let list =
    In.unit
    @@ pipe Result.ok (fun ctx () -> Service.list ctx)
    @@ Out.html Page.Admin.Mails.list

  let new_ =
    In.unit
    @@ pipe Result.ok (fun ctx () -> Events.Service.list ctx ())
    @@ Out.html (fun events ->
        Page.Admin.Mails.create ~events blank
          (Entry.of_values (Wire.Mail.encode "" blank)))

  let changed page change fields req =
    match Wire.Mail.draft fields with
    | Error errors -> respond req (Invalid errors)
    | Ok tree ->
        let tree = Option.value ~default:tree (Domain.Mail.edit change tree) in
        let subject =
          Entry.value (Entry.of_values fields)
            (Wire.Mail.Model.name Domain.Mail.Subject)
        in
        render req (page tree (Entry.of_values (Wire.Mail.encode subject tree)))

  let invalid page fields errors _ =
    Lwt.return_ok
      (page
         (Result.value ~default:blank (Wire.Mail.draft fields))
         (Entry.invalid fields errors))

  let create =
    In.language @@ fun language ->
    In.form
    @@ In.load (fun ctx -> Events.Service.list ctx ())
    @@ fun events fields req ->
    let page = Page.Admin.Mails.create ~events in
    match Wire.Mail.edit (ids events) fields with
    | Error errors -> respond req (Invalid errors)
    | Ok (Some change) -> changed page change fields req
    | Ok None ->
        pipe ~invalid:(invalid page) (Wire.Mail.parse language) Service.create
          (Out.to_route ~notice:(fun l -> l.notice.mail_added) Path.admin_mail)
          fields req

  let load (s : session) id ctx =
    let open Lwt_result.Syntax in
    let* v = Service.get ctx id in
    let+ recipient =
      match s.user.email with
      | None -> Lwt_result.return None
      | Some email ->
          Lwt_result.map Option.some
            (Service.recipient ctx (s.user, email, s.link))
    in
    (v, recipient)

  let page config req ((v : Core.Mails.view), recipient) =
    Page.Admin.Mails.view v
      ~preview:(Option.map (compose config (lang req) v.letter) recipient)

  let show config =
    framed @@ In.session
    @@ fun s ->
    In.param Path.admin_mail @@ fun id ->
    In.language @@ fun language ->
    In.unit
    @@ In.load (load s id)
    @@ fun ((v, _) as loaded) () req ->
    let tree = Wire.Mail.editing language v.letter.mail in
    render req
      (page config req loaded tree
         (Entry.of_values
            (Wire.Mail.encode
               (Domain.Text.local language v.letter.mail.subject)
               tree)))

  let update config =
    framed @@ In.session
    @@ fun s ->
    In.param Path.admin_mail @@ fun id ->
    In.language @@ fun language ->
    In.form
    @@ In.load (load s id)
    @@ fun ((v, _) as loaded) fields req ->
    let view = page config req loaded in
    match Wire.Mail.edit (ids v.letter.events) fields with
    | Error errors -> respond req (Invalid errors)
    | Ok (Some change) -> changed view change fields req
    | Ok None ->
        pipe ~invalid:(invalid view) (Wire.Mail.parse language)
          (fun ctx m -> Service.update ctx language id m)
          (Out.to_path
             ~notice:(fun l -> l.notice.saved)
             (Path.link Path.admin_mail id))
          fields req

  let delete =
    In.param Path.admin_mail_delete @@ fun id ->
    In.form
    @@ pipe (fun _ -> Ok id) Service.delete
    @@ Out.to_path
         ~notice:(fun l -> l.notice.mail_deleted)
         (Path.link Path.admin_mails ())

  let hook =
    In.param Path.admin_mail_hook @@ fun id ->
    In.form
    @@ pipe Wire.Mail.chosen (fun ctx h -> Service.hook ctx h id)
    @@ Out.to_path
         ~notice:(fun l -> l.notice.saved)
         (Path.link Path.admin_mail id)
end

module Forms = struct
  module Service = Core.Admin.Forms (Context) (Stores)

  let list =
    In.unit @@ pipe Result.ok Service.list @@ Out.html Page.Admin.Forms.list

  let show =
    In.param Path.admin_form @@ pipe Result.ok Service.get
    @@ Out.html (Page.Admin.Forms.view Viewing)

  let create =
    In.param Path.admin_event_forms @@ fun id ->
    In.language @@ fun language ->
    In.form
    @@ pipe
         ~invalid:
           (Invalid.load
              (fun ctx -> Events.Service.get ctx id)
              (fun v s -> Page.Admin.Events.view (Open (Adding, s)) v))
         (Wire.Form.decode language)
         (fun ctx f -> Service.create ctx id f)
    @@ Out.redirect ~notice:(fun l -> l.notice.form_added) form

  let update =
    In.param Path.admin_form @@ fun id ->
    In.language @@ fun language ->
    In.form
    @@ pipe
         ~invalid:
           (Invalid.load
              (fun ctx -> Service.get ctx id)
              (fun v s -> Page.Admin.Forms.view (Open (Renaming, s)) v))
         Wire.Form.title
         (fun ctx title -> Service.update ctx language id title)
    @@ Out.to_path ~notice:(fun l -> l.notice.saved) (form id)

  let delete =
    In.param Path.admin_form_delete @@ fun id ->
    In.form
    @@ pipe (fun _ -> Ok id) Service.delete
    @@ Out.redirect
         ~notice:(fun l -> l.notice.form_deleted)
         (Option.fold ~none:(Path.link Path.admin_forms ()) ~some:event)
end

module Questions = struct
  module Service = Core.Admin.Questions (Context) (Stores)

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
    @@ Out.to_path ~notice:(fun l -> l.notice.question_added) (form id)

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
    | Saved f -> Out.to_path ~notice:(fun l -> l.notice.saved) (form f) () req
    | Lossy { form; language; question; lost } ->
        Out.html (Page.Admin.Forms.lossy form language lost) question req

  let move =
    In.param Path.admin_question_move @@ fun id ->
    In.form
    @@ pipe Wire.Form.move (fun ctx direction -> Service.move ctx id direction)
    @@ Out.redirect ~notice:(fun l -> l.notice.question_moved) form

  let delete =
    In.param Path.admin_question_delete @@ fun id ->
    In.form
    @@ pipe (fun _ -> Ok id) Service.delete
    @@ Out.redirect ~notice:(fun l -> l.notice.question_removed) form
end

module Translations = struct
  module Service = Core.Admin.Translations (Context) (Stores)

  let list =
    In.query
    @@ pipe Platform.Service.Listing.decode Service.list
    @@ Out.html Page.Admin.Translations.view

  let show (config : Config.t) =
    In.param Path.admin_translation @@ fun id ->
    In.unit
    @@ pipe Result.ok (fun ctx () -> Service.get ctx id)
    @@ Out.html
         (Page.Admin.Translations.edit
            (Option.fold ~none:Page.Admin.Translations.Off
               ~some:(fun _ -> Page.Admin.Translations.On [])
               config.ai))

  let update =
    In.param Path.admin_translation @@ fun id ->
    In.form
    @@ pipe Wire.Localised.decode (fun ctx translations ->
        Service.update ctx id translations)
    @@ Out.to_route ~notice:(fun l -> l.notice.saved) Path.admin_translations

  let suggest (config : Config.t) =
    match config.ai with
    | None -> not_found
    | Some ai -> (
        In.param Path.admin_translation_suggest @@ fun id ->
        In.form
        @@ pipe
             (fun _ -> Ok id)
             (fun ctx id ->
               let open Lwt_result.Syntax in
               let* t = Service.get ctx id in
               let+ use = Service.use ctx id in
               (use, t))
        @@ fun (use, t) req ->
        match%lwt Core.Suggestion.suggest ai use t.text with
        | Ok suggested ->
            Out.html (Page.Admin.Translations.edit (On suggested)) t req
        | Error reason ->
            Dream.log "text %d not suggested: %s"
              (Domain.Localised.id_to_int id)
              reason;
            Out.to_path
              ~notice:(fun l -> l.notice.not_suggested)
              (Path.link Path.admin_translation id)
              () req)
end

module Responses = struct
  module Service = Core.Admin.Responses (Context) (Stores)

  let overview =
    In.query
    @@ pipe Wire.Selection.by_event (fun ctx filter ->
        Service.overview ctx filter |> Lwt_result.map (fun s -> (s, filter)))
    @@ Out.html Page.Admin.Responses.view

  let answers =
    In.query
    @@ pipe Wire.Selection.decode (fun ctx -> function
      | Some (selection : Wire.Selection.t) ->
          Service.answers ctx selection.scope selection.question
          |> Lwt_result.map (fun x -> Some (x, selection))
      | None -> Lwt_result.return None)
    @@ function
    | Some (x, selection) -> Out.html (Page.Admin.Answers.view x) selection
    | None -> Out.to_route Path.admin_responses ()
end
