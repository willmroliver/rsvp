open Tyxml.Html
open Platform.Ui
module Lists = Proof.Lists

type mode = Live | Preview
type arrival = Opened | Moved of Wire.Welcome.action | Stayed

let style = Css.welcome
let form_id = "welcome"

let submit ?(a = []) action content =
  button
    ~a:
      (a_button_type `Submit :: a_form form_id
      :: a_name Wire.Welcome.action_name
      :: a_text_value (Wire.Welcome.encode_action action)
      :: a)
    content

let next (l : Lang.t) =
  submit ~a:[ a_user_data "primary" "" ] `Next [ txt l.welcome.next ]

let back (l : Lang.t) =
  submit
    ~a:[ a_class [ Forms.Class.quiet ] ]
    `Back
    [ Icon.(view ArrowLeft); txt l.welcome.back ]

let send (l : Lang.t) =
  submit ~a:[ a_user_data "primary" "" ] `Send [ txt l.welcome.send_rsvp ]

let questions inputs = div ~a:[ a_user_data "questions" "" ] inputs

let review (l : Lang.t) (v : Core.Welcome.view) (t : Domain.Welcome.t) answers
    profile address (earlier : Domain.Welcome.t) =
  let part title rows =
    [
      section
        [
          Stack.view ~dir:Row ~spread:true
            [
              h3 [ txt title ];
              submit
                ~a:[ a_class [ Forms.Class.quiet ] ]
                (`Change (Domain.Welcome.name earlier))
                [ Icon.(view Pencil); txt l.welcome.change ];
            ];
          Details.view rows;
        ];
    ]
  in
  match earlier.stage with
  | Attending focus ->
      let r = Lists.here focus in
      part
        (Domain.Text.local l.language r.event.title)
        [ (l.welcome.will_you_join_us, Part.Response.label l r.response) ]
  | Replied { step = Event_forms { forms }; _ } ->
      part l.welcome.your_answers
        (Part.Question.display l
           (Domain.Form.questions (Lists.to_list forms))
           answers t.user.id)
  | Replied { step = Profile _; _ } ->
      part l.welcome.about_you
        (Part.Question.display l v.questions profile t.user.id)
  | Replied { step = Address _; _ } ->
      part l.address.postal [ Record.Address.summary l address ]
  | Replied { step = Confirm _; _ } -> []

let stage (l : Lang.t) maps (v : Core.Welcome.view) entry (t : Domain.Welcome.t)
    =
  match t.stage with
  | Attending focus ->
      let r = Lists.here focus in
      let title, intro, actions =
        match Lists.previous focus with
        | None ->
            ( l.welcome.hello
                ~name:(Domain.Text.to_string t.user.profile.first_name),
              [ p [ txt l.site.glad_youre_here ] ],
              [ next l ] )
        | Some _ -> (l.welcome.and_then, [], [ next l; back l ])
      in
      ( title,
        intro
        @ [
            section
              (Part.Event.view l maps r.event
              @ [
                  Part.Response.choice l ~label:l.welcome.will_you_join_us entry
                    t.user.id r.event;
                ]);
          ],
        actions )
  | Replied { step = Event_forms { forms }; _ } ->
      ( l.welcome.ask_a_few_things,
        [
          questions
            (Part.Question.inputs l entry t.user.id (Lists.to_list forms));
        ],
        [ next l; back l ] )
  | Replied { step = Profile _; _ } ->
      ( l.welcome.how_can_we_look_after_you,
        [
          p [ txt l.welcome.anything_for_the_day ];
          questions
            (List.filter_map
               (Part.Question.input l entry t.user.id)
               v.questions);
        ],
        [ next l; back l ] )
  | Replied { step = Address _; _ } ->
      ( l.welcome.where_to_post,
        p [ txt l.welcome.address_is_optional ] :: Record.Address.inputs l entry,
        [ next l; back l ] )
  | Replied { step = Confirm { answers; profile; address }; _ } ->
      ( l.welcome.confirm,
        List.concat_map
          (review l v t answers profile address)
          (Domain.Welcome.earlier t),
        [ send l; back l ] )

let progress (l : Lang.t) t =
  let n, total = Domain.Welcome.progress t in
  div
    ~a:
      [
        a_user_data "progress" "";
        a_role [ "img" ];
        a_aria "label" [ l.welcome.step ~step:n ~steps:total ];
      ]
    (List.init n (fun _ -> span ~a:[ a_user_data "filled" "" ] [])
    @ List.init (total - n) (fun _ -> span []))

let moved = function
  | Opened | Stayed -> []
  | Moved (`Next | `Send | `Skip) -> [ a_user_data "moved" "next" ]
  | Moved (`Back | `Change _) -> [ a_user_data "moved" "back" ]

let cover (ctx : Common.Context.t) =
  let l = ctx.lang in
  dialog
    ~a:[ Css.cls style; a_user_data "cover" ""; a_open () ]
    [
      Part.Art.view ~a:[ a_fetchpriority `High ] ~alt:l.home.house_photo Poster;
      div
        ~a:
          [
            a_user_data "languages" "";
            a_role [ "group" ];
            a_aria "label" [ l.nav.language ];
          ]
        (Layout.languages ~a:[ a_class [ Forms.Class.quiet ] ] ctx);
      form
        ~a:[ a_method `Dialog ]
        [
          button
            ~a:[ a_button_type `Submit; a_class [ Forms.Class.quiet ] ]
            [ txt l.welcome.open_invitation ];
        ];
    ]

let page ~title ?(progress = []) ?(actions = []) mode arrival
    (ctx : Common.Context.t) content =
  Layout.page
    ~area:(match mode with Live -> Journey | Preview -> Guest)
    ~title ctx
    ((match arrival with Opened -> [ cover ctx ] | Moved _ | Stayed -> [])
    @ (match mode with
      | Live -> []
      | Preview ->
          [ Notice.view Warning ctx.lang.preview.nothing_saved_or_sent ])
    @ [
        Card.view
          [
            div
              ~a:(Css.cls style :: moved arrival)
              (progress @ [ div ~a:[ a_user_data "step" "" ] content ]);
          ];
      ]
    @
    match actions with
    | [] -> []
    | _ :: _ -> [ div ~a:[ Css.cls style; a_user_data "actions" "" ] actions ])

let skip = "skip"

let contact ?notice c arrival entry (ctx : Common.Context.t) =
  let l = ctx.lang in
  let title, body, actions =
    match c with
    | Domain.Welcome.Asking ->
        ( l.welcome.first_your_email,
          [
            p [ txt l.welcome.why_we_ask_for_email ];
            Record.User.input l entry Domain.User.Email;
          ],
          [
            Toggle.control ~id:skip ~checked:false;
            Toggle.off
              [
                submit
                  ~a:[ a_user_data "primary" "" ]
                  `Next
                  [ txt l.welcome.send_me_a_code ];
              ];
            Toggle.button ~classes:[ Forms.Class.quiet ] ~id:skip
              [ txt l.welcome.skip ]
              [ txt l.welcome.add_my_email ];
            Toggle.on
              [
                small [ txt l.welcome.skip_are_you_sure ];
                submit
                  ~a:[ a_class [ Forms.Class.quiet ] ]
                  `Skip
                  [ txt l.welcome.skip_anyway ];
              ];
          ] )
    | Checking email ->
        ( l.welcome.check_your_email,
          p
            [
              txt
                (l.welcome.code_sent_to
                   ~email:(Domain.Contact.email_to_string email)
                   ~minutes:Part.Code.minutes);
            ]
          :: Part.Code.inputs l email entry,
          [
            submit
              ~a:[ a_user_data "primary" "" ]
              `Next
              [ txt l.welcome.confirm ];
            back l;
          ] )
  in
  page ~title ~actions Live arrival ctx
    (Option.fold ~none:[]
       ~some:(fun say -> [ Notice.view Warning (say l) ])
       notice
    @ [
        Forms.post
          ~a:[ a_id form_id ]
          ~csrf:ctx.csrf
          ~action:(Path.link Path.welcome_contact ())
          (Entry.problems l.words entry
          @ Forms.hidden (Wire.Welcome.stage_name, Wire.Welcome.contact_name c)
            :: body);
      ])

let view (v : Core.Welcome.view) mode arrival t entry (ctx : Common.Context.t) =
  let shown =
    Wire.Welcome.stage_name :: Wire.Welcome.action_name
    :: Wire.Welcome.names v.questions t
  in
  let title, body, actions = stage ctx.lang ctx.maps v entry t in
  page ~title
    ~progress:[ progress ctx.lang t ]
    ~actions mode arrival ctx
    [
      Forms.post
        ~a:[ a_id form_id ]
        ~csrf:ctx.csrf
        ~action:
          (match mode with
          | Live -> Path.link Path.welcome ()
          | Preview -> Path.link Path.admin_preview ())
        (Entry.problems ctx.lang.words entry
        @ List.map Forms.hidden
            (List.filter (fun (k, _) -> not (List.mem k shown)) entry.values)
        @ [ Forms.hidden (Wire.Welcome.stage_name, Wire.Welcome.name t) ]
        @ body);
    ]

let calendar ?passkey mode ~onward feed events (ctx : Common.Context.t) =
  let l = ctx.lang in
  page ~title:l.welcome.see_you_there
    ~actions:
      [
        Forms.button_link
          ~a:[ a_user_data "primary" "" ]
          (Path.link onward ())
          [ txt l.welcome.continue ];
      ]
    mode (Moved `Send) ctx
    ([
       p [ txt l.welcome.add_days_to_calendar ];
       a
         ~a:[ a_href (feed l.language); a_class [ Forms.Class.button ] ]
         [ Icon.(view CalendarPlusOutline); txt l.home.add_all_to_calendar ];
     ]
    @ List.map
        (fun (e : Domain.Event.(id t)) ->
          section
            [
              h3 [ txt (Domain.Text.local l.language e.title) ];
              p [ txt (Record.Event.schedule l e.schedule) ];
              Part.Event.calendar l e;
            ])
        (Lists.to_list events)
    @ Option.fold ~none:[]
        ~some:(fun (user, challenge, rp) ->
          [
            section
              [
                h3 [ txt l.passkey.sign_in_faster ];
                Part.Passkey.create ~action:Path.passkey_save ~challenge ~rp
                  user ~prompt:l.passkey.save_on_this_device
                  ~submit:l.passkey.save_a_passkey ctx;
              ];
          ])
        passkey
    @ [
        Part.Art.view
          ~a:[ a_user_data "writes" "" ]
          ~alt:l.home.signature Signature;
      ])
