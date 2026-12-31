open Tyxml.Html
open Platform.Ui
module Lists = Proof.Lists

let style = Css.mails

let hook (l : Lang.t) = function
  | Domain.Mail.Invited -> l.mails.with_invitation_links
  | Replied -> l.mails.as_rsvp_copies

let list mails (ctx : Common.Context.t) =
  let l = ctx.lang in
  Layout.admin ~title:l.nav.mails
    ~actions:
      [
        Forms.button_link
          (Path.link Path.admin_mail_new ())
          [ Icon.(view Plus); txt l.mails.new_email ];
      ]
    ctx
    [
      p [ txt l.mails.intro ];
      Table.view ~empty:l.mails.no_emails_yet
        ~headers:[ l.mails.subject; l.mails.sent ]
        ~row:(fun ((m : (_, _) Domain.Mail.t), hooks) ->
          [
            [
              Forms.link
                (Path.link Path.admin_mail m.id)
                [ txt (Domain.Text.local l.language m.subject) ];
            ];
            [ txt (String.concat ", " (List.map (hook l) hooks)) ];
          ])
        mails;
    ]

let titled (l : Lang.t) title =
  Option.fold ~none:"" ~some:(Domain.Text.local l.language) title

let photo (l : Lang.t) ~available id =
  Option.fold ~none:"" ~some:(Record.Photo.name l)
    (Core.Mails.photo available id)

let thumbnail (ctx : Common.Context.t) ~available id =
  Option.fold ~none:[]
    ~some:(fun p -> [ Part.Photo.image ~sizes:"6rem" ctx p ])
    (Core.Mails.photo available id)

let named (l : Lang.t) ~available = function
  | Domain.Mail.Text _ -> l.mails.paragraph
  | Header _ -> l.mails.heading
  | Divider -> l.mails.divider
  | Event id ->
      l.mails.event
        ~title:
          (titled l
             (Option.map
                (fun (e : _ Domain.Event.t) -> e.title)
                (Core.Mails.event available id)))
  | Form id ->
      l.mails.form
        ~title:
          (titled l
             (Option.map
                (fun (f : _ Domain.Form.t) -> f.title)
                (Core.Mails.form available id)))
  | Photo (_, id) -> l.mails.photo ~name:(photo l ~available id)
  | Album id ->
      l.mails.album
        ~title:
          (titled l
             (Option.map
                (fun (a : _ Domain.Photo.Album.t) -> a.title)
                (Core.Mails.album available id)))
  | Invite -> l.mails.their_invitation
  | Replies -> l.mails.their_replies
  | Row _ -> l.mails.row
  | Col _ -> l.mails.column

let icon = function
  | Domain.Mail.Text _ -> Icon.Text
  | Header _ -> FormatHeaderPound
  | Divider -> Minus
  | Event _ -> CalendarOutline
  | Form _ -> ClipboardTextOutline
  | Photo (Inline, _) -> ImageOutline
  | Photo (Attached, _) -> Paperclip
  | Album _ -> ImageMultipleOutline
  | Invite -> EmailOpenOutline
  | Replies -> AccountCheckOutline
  | Row _ -> ViewColumnOutline
  | Col _ -> RectangleOutline

let group (l : Lang.t) = function
  | Domain.Mail.Text _ | Header _ | Divider -> l.mails.writing
  | Invite | Replies -> l.mails.for_the_guest
  | Row _ | Col _ -> l.mails.layout
  | Event _ -> l.nav.events
  | Form _ -> l.nav.forms
  | Photo _ -> l.nav.photos
  | Album _ -> l.nav.albums

let chooser (ctx : Common.Context.t) ~grouped path id =
  Menu.view
    ~id:(Wire.Mail.named "choose" path)
    [ Icon.view ImageOutline; txt ctx.lang.mails.choose_photo ]
    (List.map
       (fun (album, photos) ->
         details
           (summary
              [
                txt
                  (Option.fold ~none:ctx.lang.albums.not_in_album
                     ~some:(fun (a : _ Domain.Photo.Album.t) ->
                       Domain.Text.local ctx.lang.language a.title)
                     album);
              ])
           [
             Part.Photo.pick ~kind:`Radio
               ~chosen:[ Wire.Photo.id_codec.encode id ]
               ctx
               ~name:(Wire.Mail.photo_name path)
               photos;
           ])
       grouped)

let rec part (ctx : Common.Context.t) ~available ~grouped entry ~siblings path e
    =
  let l = ctx.lang in
  let ids = Core.Mails.ids available in
  let action ?(tone = Forms.Class.quiet) change =
    [
      a_button_type `Submit;
      a_name Wire.Mail.action;
      a_text_value ((Wire.Mail.edit_codec ids).encode change);
      a_class [ tone ];
    ]
  in
  let button ?tone change icon label =
    Tyxml.Html.button ~a:(action ?tone change) [ Icon.view icon; txt label ]
  in
  let tool change icon label =
    Tyxml.Html.button
      ~a:(a_aria "label" [ label ] :: a_title label :: action change)
      [ Icon.view icon ]
  in
  let controls =
    match List.rev path with
    | [] -> []
    | i :: _ ->
        [
          div
            ~a:[ a_user_data "controls" "" ]
            ((if i > 0 then [ tool (Up path) ChevronUp l.words.move_up ] else [])
            @ (if i < siblings - 1 then
                 [ tool (Down path) ChevronDown l.words.move_down ]
               else [])
            @
            if siblings > 1 then
              [
                Delete.confirm
                  ~id:(Wire.Mail.named "part" path)
                  (button ~tone:Forms.Class.danger (Remove path) TrashCanOutline
                     l.words.remove);
              ]
            else []);
        ]
  in
  let text widget label =
    Widget.render ~words:l.words ~name:(Wire.Mail.text_name path) ~label
      ~encode:(fun s -> [ s ])
      widget entry
  in
  let note s = [ p [ small [ txt s ] ] ] in
  let body =
    match e with
    | Domain.Mail.Text _ ->
        [ text (Area { placeholder = "" }) l.mails.paragraph ]
    | Header _ ->
        [
          Widget.render ~words:l.words
            ~name:(Wire.Mail.level_name path)
            ~label:l.mails.size
            ~encode:(fun level -> [ Wire.Mail.level_codec.encode level ])
            (Segments
               (List.map
                  (fun level -> (level, Wire.Mail.level_codec.encode level))
                  Domain.Mail.levels))
            entry;
          text (Input { kind = Text; placeholder = "" }) l.mails.heading;
        ]
    | Event _ -> note l.mails.event_note
    | Form _ -> note l.mails.form_note
    | Photo (_, id) ->
        thumbnail ctx ~available id
        @ [
            Widget.render ~words:l.words
              ~name:(Wire.Mail.placement_name path)
              ~label:l.mails.placement
              ~encode:(fun p -> [ Wire.Mail.placement_codec.encode p ])
              (Segments
                 [
                   (Domain.Mail.Inline, l.mails.in_the_email);
                   (Attached, l.mails.attached);
                 ])
              entry;
            chooser ctx ~grouped path id;
          ]
    | Album _ -> note l.mails.album_note
    | Invite -> note l.mails.invitation_note
    | Replies -> note l.mails.replies_note
    | Divider -> []
    | Row children | Col children ->
        List.mapi
          (fun i child ->
            part ctx ~available ~grouped entry ~siblings:(Lists.length children)
              (path @ [ i ]) child)
          (Lists.to_list children)
        @
        let menu = Wire.Mail.named "add" path in
        [
          Menu.view ~id:menu
            [ Icon.view Plus; txt l.mails.add_part ]
            (List.map
               (fun (blanks : _ Lists.non_empty) ->
                 fieldset
                   ~legend:(legend [ txt (group l blanks.head) ])
                   (List.map
                      (fun blank ->
                        button
                          (Add (path, blank))
                          (icon blank)
                          (match blank with
                          | Domain.Mail.Photo _ -> l.photos.photo
                          | blank -> named l ~available blank))
                      (Lists.to_list blanks)))
               (Lists.group (group l) (Wire.Mail.blanks ids)));
        ]
  in
  fieldset
    ~a:[ a_user_data "part" "" ]
    ~legend:
      (legend
         (match path with
         | [] -> [ txt l.mails.content ]
         | _ -> [ Icon.view (icon e); span [ txt (named l ~available e) ] ]))
    (controls @ body)

let editor (ctx : Common.Context.t) ~action ~available ~grouped tree entry =
  let l = ctx.lang in
  let content = Wire.Mail.Model.name Domain.Mail.Content in
  Forms.form
    ~a:[ Css.cls style ]
    ~csrf:ctx.csrf ~action
    ~submit:[ txt l.words.save ]
    ([
       button
         ~a:
           [
             a_button_type `Submit;
             a_user_data "default" "";
             a_tabindex (-1);
             a_aria "hidden" [ "true" ];
           ]
         [ txt l.words.save ];
     ]
    @ Entry.problems l.words entry
    @ [
        Widget.render ~words:l.words
          ~name:(Wire.Mail.Model.name Domain.Mail.Subject)
          ~label:l.mails.subject
          ~encode:(fun s -> [ s ])
          (Input { kind = Text; placeholder = "" })
          entry;
        Forms.hidden (content, Entry.value entry content);
        part ctx ~available ~grouped entry ~siblings:1 [] tree;
      ])

let create ~available ~grouped tree entry (ctx : Common.Context.t) =
  Layout.admin ~title:ctx.lang.mails.new_email
    ~crumbs:[ (ctx.lang.nav.mails, Path.link Path.admin_mails ()) ]
    ctx
    [
      Card.view
        [
          editor ctx
            ~action:(Path.link Path.admin_mails ())
            ~available ~grouped tree entry;
        ];
    ]

let message (l : Lang.t) (m : Platform.Mail.t) =
  section
    ~a:[ Css.cls style ]
    [
      Details.view
        ([ (l.mails.subject, m.subject); (l.mails.addressed_to, m.to_) ]
        @
        match m.attachments with
        | [] -> []
        | attachments ->
            [
              ( l.mails.attachments,
                String.concat ", "
                  (List.map
                     (fun (a : Platform.Mail.attachment) -> a.name)
                     attachments) );
            ]);
      iframe
        ~a:
          [
            a_srcdoc m.html;
            a_sandbox [ `Allow_same_origin ];
            a_title l.mails.preview;
          ]
        [];
      details (summary [ txt l.mails.plain_text ]) [ pre [ txt m.text ] ];
    ]

let view (v : Core.Mails.view) ~preview tree entry (ctx : Common.Context.t) =
  let l = ctx.lang in
  let mail = v.letter.mail in
  let hooked =
    List.filter_map
      (fun (h, id) -> if id = mail.id then Some h else None)
      v.hooks
  in
  Layout.admin
    ~title:(Domain.Text.local l.language mail.subject)
    ~crumbs:[ (l.nav.mails, Path.link Path.admin_mails ()) ]
    ~actions:
      (Forms.button_link
         (Path.link Path.admin_mail_send mail.id)
         [ Icon.(view SendOutline); txt l.mails.send ]
      ::
      (match hooked with
      | [] ->
          [
            Delete.standalone ~label:l.mails.delete_email
              (Delete.make ~id:"mail"
                 (Path.link Path.admin_mail_delete mail.id))
              ~csrf:ctx.csrf;
          ]
      | _ :: _ -> []))
    ctx
    [
      Card.view
        [
          editor ctx
            ~action:(Path.link Path.admin_mail mail.id)
            ~available:v.letter.available ~grouped:v.grouped tree entry;
        ];
      Card.view
        (h2 [ txt l.mails.when_its_sent ]
         ::
         (match hooked with
         | [] -> []
         | _ :: _ -> [ p [ small [ txt l.mails.cant_delete_while_sent ] ] ])
        @ List.map
            (fun h ->
              div
                ~a:[ Css.cls Css.mails_hook ]
                [
                  Stack.view ~dir:Row ~spread:true
                    [
                      span [ txt (hook l h) ];
                      (match List.assoc_opt h v.hooks with
                      | Some id when id = mail.id ->
                          small [ txt l.mails.this_email ]
                      | Some _ | None ->
                          Forms.button_form ~csrf:ctx.csrf
                            ~action:(Path.link Path.admin_mail_hook mail.id)
                            ~fields:
                              [
                                (Wire.Mail.hook, Wire.Mail.hook_codec.encode h);
                              ]
                            ~a:[ a_class [ Forms.Class.quiet ] ]
                            [ Icon.(view Check); txt l.mails.use_this_one ]);
                    ];
                ])
            Domain.Mail.hooks);
      Card.view
        (h2 [ txt l.mails.preview ]
        :: p [ txt l.mails.preview_explained ]
        ::
        (match preview with
        | None -> [ Notice.view Warning l.mails.add_email_to_preview ]
        | Some m -> [ message l m ]));
    ]

let send (v : Core.Mails.sending) (ctx : Common.Context.t) =
  let l = ctx.lang in
  let one (text, key) = (text, Domain.User.only (Lists.singleton key)) in
  let audiences title choices =
    [
      strong [ txt title ];
      Tabs.view ~label:title
        (List.map
           (fun (text, audience) ->
             ( text,
               Path.with_query
                 (Wire.Mail.audience_query audience)
                 (Path.link Path.admin_mail_send v.mail.id),
               audience = v.audience ))
           choices);
    ]
  in
  let guest (u : Domain.User.t) =
    let notes =
      (match u.profile.email with
        | Some _ -> []
        | None -> [ l.mails.no_email_address ])
      @ (if
           List.exists
             (fun link -> Option.is_some (Domain.Auth.user link u.id))
             v.links
         then []
         else [ l.mails.no_invitation_link ])
      @ if List.mem u.id v.received then [ l.mails.has_had_it ] else []
    in
    (u.id, String.concat " · " (Domain.User.full_name u :: notes))
  in
  let chosen = List.map Wire.User.id_codec.encode v.chosen in
  Layout.admin ~title:l.mails.send
    ~crumbs:
      [
        (l.nav.mails, Path.link Path.admin_mails ());
        ( Domain.Text.local l.language v.mail.subject,
          Path.link Path.admin_mail v.mail.id );
      ]
    ctx
    [
      Card.view
        [
          h2 [ txt l.mails.choose ];
          div
            ~a:[ Css.cls Css.mails_audiences ]
            (audiences l.nav.guests [ (l.mails.everyone, Domain.User.everyone) ]
            @ List.concat_map
                (fun (e : _ Domain.Event.t) ->
                  audiences
                    (Domain.Text.local l.language e.title)
                    (List.map one
                       [
                         (l.mails.invited, Domain.Mail.Invitees e.id);
                         (l.mails.accepted, Responded (e.id, Accepted));
                         (l.mails.declined, Responded (e.id, Declined));
                         (l.mails.yet_to_reply, Unreplied e.id);
                       ]))
                v.events
            @ List.concat_map
                (fun (f : _ Domain.Form.t) ->
                  audiences
                    (Domain.Text.local l.language f.title)
                    [
                      one (l.mails.not_yet_answered, Domain.Mail.Unanswered f.id);
                    ])
                v.forms);
        ];
      Card.view
        [
          Forms.form
            ~a:[ Css.cls Css.mails_send ]
            ~csrf:ctx.csrf
            ~action:(Path.link Path.admin_mail_send v.mail.id)
            ~submit:[ txt l.mails.send_to_chosen ]
            ~actions:[ span ~a:[ a_user_data "chosen" l.mails.chosen ] [] ]
            (p [ txt l.mails.send_explained ]
            :: List.map
                 (fun (h : Domain.Household.t) ->
                   Choices.view ~look:Switches ~kind:`Checkbox
                     ~name:Wire.Mail.guest
                     ~id:
                       ("household-"
                       ^ string_of_int (Domain.Household.Id.to_int h.id))
                     ~legend:
                       (Option.fold
                          ~none:(Record.Household.names h.users)
                          ~some:Domain.Text.to_string h.settings.name)
                     ~chosen
                     (List.map
                        (fun u ->
                          let id, text = guest u in
                          (Wire.User.id_codec.encode id, text))
                        (Lists.to_list h.users)))
                 v.households);
        ];
    ]
