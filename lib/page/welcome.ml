open Tyxml.Html
open Platform.Ui
module D = Domain
module W = Wire.Welcome
module Lists = Platform.Proof.Lists

type mode = Live | Preview
type arrival = Opened | Moved of W.action | Stayed

let style = Css.welcome
let form_id = "welcome"

let submit ?(a = []) action content =
  button
    ~a:
      (a_button_type `Submit :: a_form form_id :: a_name W.action_name
      :: a_text_value (W.action_codec.encode action)
      :: a)
    content

let next (l : Lang.t) =
  submit ~a:[ a_user_data "primary" "" ] Next [ txt l.welcome.next ]

let back (l : Lang.t) =
  submit
    ~a:[ a_class [ Forms.Class.quiet ] ]
    Back
    [ Icon.(view ArrowLeft); txt l.welcome.back ]

let send (l : Lang.t) =
  submit ~a:[ a_user_data "primary" "" ] Send [ txt l.welcome.send ]

let questions inputs = div ~a:[ a_user_data "questions" "" ] inputs

let review (l : Lang.t) (v : Core.Welcome.view) (t : D.Welcome.t) answers
    profile address (earlier : D.Welcome.t) =
  let part title rows =
    [
      section
        [
          Stack.view ~dir:Row ~spread:true
            [
              h3 [ txt title ];
              submit
                ~a:[ a_class [ Forms.Class.quiet ] ]
                (Change (W.name earlier))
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
        (D.Text.local l.language r.event.title)
        [ (l.welcome.join, Part.Response.label l r.response) ]
  | Replied { step = Event_forms { forms }; _ } ->
      part l.welcome.answers
        (Part.Question.display l
           (D.Form.questions (Lists.to_list forms))
           answers t.user.id)
  | Replied { step = Profile _; _ } ->
      part l.welcome.about (Part.Question.display l v.profile profile t.user.id)
  | Replied { step = Address _; _ } ->
      part l.address.postal [ Record.Address.summary l address ]
  | Replied { step = Confirm _; _ } -> []

let stage (l : Lang.t) maps (v : Core.Welcome.view) entry (t : D.Welcome.t) =
  match t.stage with
  | Attending focus ->
      let r = Lists.here focus in
      let title, intro, actions =
        match Lists.previous focus with
        | None ->
            ( l.welcome.hello ~name:(D.Text.to_string t.user.first_name),
              [ p [ txt l.site.welcome ] ],
              [ next l ] )
        | Some _ -> (l.welcome.after, [], [ next l; back l ])
      in
      ( title,
        intro
        @ [
            section
              (Part.Event.view l maps r.event
              @ [
                  Part.Response.choice l ~label:l.welcome.join entry t.user.id
                    r.event;
                ]);
          ],
        actions )
  | Replied { step = Event_forms { forms }; _ } ->
      ( l.welcome.questions,
        [
          questions
            (Part.Question.inputs l entry t.user.id (Lists.to_list forms));
        ],
        [ next l; back l ] )
  | Replied { step = Profile _; _ } ->
      ( l.welcome.look_after,
        [
          p [ txt l.welcome.about_prompt ];
          questions (List.map (Part.Question.input l entry t.user.id) v.profile);
        ],
        [ next l; back l ] )
  | Replied { step = Address _; _ } ->
      ( l.welcome.address,
        p [ txt l.welcome.address_prompt ] :: Record.Address.inputs l entry,
        [ next l; back l ] )
  | Replied { step = Confirm { answers; profile; address }; _ } ->
      ( l.welcome.confirm,
        List.concat_map
          (review l v t answers profile address)
          (D.Welcome.earlier t),
        [ send l; back l ] )

let progress (l : Lang.t) t =
  let n, total = D.Welcome.progress t in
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
  | Moved (Next | Send | Skip) -> [ a_user_data "moved" "next" ]
  | Moved (Back | Change _) -> [ a_user_data "moved" "back" ]

let cover (ctx : Common.Context.t) =
  let l = ctx.lang in
  dialog
    ~a:[ Css.cls style; a_user_data "cover" ""; a_open () ]
    [
      Part.Art.view ~a:[ a_fetchpriority `High ] ~alt:l.home.house Poster;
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
  Layout.page ~title ctx
    ((match arrival with Opened -> [ cover ctx ] | Moved _ | Stayed -> [])
    @ (match mode with
      | Live -> []
      | Preview -> [ Notice.view Warning ctx.lang.preview.banner ])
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
    | D.Welcome.Asking ->
        ( l.welcome.email_title,
          [
            p [ txt l.welcome.email_prompt ];
            Record.User.input l entry D.User.Email;
          ],
          [
            Toggle.control ~id:skip ~checked:false;
            Toggle.off
              [
                submit
                  ~a:[ a_user_data "primary" "" ]
                  Next
                  [ txt l.welcome.send_code ];
              ];
            Toggle.button ~classes:[ Forms.Class.quiet ] ~id:skip
              [ txt l.welcome.skip ]
              [ txt l.welcome.add_email ];
            Toggle.on
              [
                small [ txt l.welcome.skip_warning ];
                submit
                  ~a:[ a_class [ Forms.Class.quiet ] ]
                  Skip
                  [ txt l.welcome.skip_anyway ];
              ];
          ] )
    | Checking email ->
        let address = D.Contact.email_to_string email in
        ( l.welcome.check_title,
          [
            p
              [
                txt
                  (l.welcome.check_prompt ~email:address
                     ~minutes:(string_of_int (D.Code.lifetime / 60)));
              ];
            Forms.hidden (Wire.Auth.address, address);
            Widget.render ~words:l.words ~name:Wire.Auth.code
              ~label:l.sign_in.code
              ~encode:(fun s -> [ s ])
              (Input { kind = Code; placeholder = "" })
              entry;
          ],
          [
            submit
              ~a:[ a_user_data "primary" "" ]
              Next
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
          @ (Forms.hidden (W.stage_name, W.contact_name c) :: body));
      ])

let view (v : Core.Welcome.view) mode arrival t entry (ctx : Common.Context.t) =
  let shown = W.stage_name :: W.action_name :: W.names v.profile t in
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
        @ [ Forms.hidden (W.stage_name, W.name t) ]
        @ body);
    ]

let calendar ?passkey mode ~onward feed events (ctx : Common.Context.t) =
  let l = ctx.lang in
  page ~title:l.welcome.see_you
    ~actions:
      [
        Forms.button_link
          ~a:[ a_user_data "primary" "" ]
          (Path.link onward ())
          [ txt l.welcome.continue ];
      ]
    mode (Moved Send) ctx
    ([
       p [ txt l.welcome.calendar ];
       a
         ~a:[ a_href (feed l.language); a_class [ Forms.Class.button ] ]
         [ Icon.(view CalendarPlusOutline); txt l.home.calendar ];
     ]
    @ List.map
        (fun (e : D.Event.id D.Event.t) ->
          section
            [
              h3 [ txt (D.Text.local l.language e.title) ];
              p [ txt (Record.Event.schedule l e.schedule) ];
              Part.Event.calendar l e;
            ])
        (Lists.to_list events)
    @ Option.fold ~none:[]
        ~some:(fun (user, challenge, rp) ->
          [
            section
              [
                h3 [ txt l.passkey.save_title ];
                Part.Passkey.create ~action:Path.passkey_save ~challenge ~rp
                  user ~prompt:l.passkey.save_prompt ~submit:l.passkey.save ctx;
              ];
          ])
        passkey
    @ [
        Part.Art.view
          ~a:[ a_user_data "writes" "" ]
          ~alt:l.home.signature Signature;
      ])
