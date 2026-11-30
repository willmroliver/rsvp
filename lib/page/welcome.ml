open Tyxml.Html
open Platform.Ui
module D = Domain
module W = Wire.Welcome
module Lists = Platform.Proof.Lists

let style = Css.welcome

let submit ?(a = []) action content =
  button
    ~a:
      (a_button_type `Submit :: a_name W.action_name
      :: a_text_value (W.action_codec.encode action)
      :: a)
    content

let next (l : Lang.t) =
  submit ~a:[ a_user_data "primary" "" ] Next [ txt l.welcome.next ]

let back (l : Lang.t) =
  submit ~a:[ a_class [ "quiet" ] ] Back [ txt l.welcome.back ]

let send (l : Lang.t) =
  submit ~a:[ a_user_data "primary" "" ] Send [ txt l.welcome.send ]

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
                ~a:[ a_class [ "quiet" ] ]
                (Change (W.name earlier))
                [ txt l.welcome.change ];
            ];
          Details.view rows;
        ];
    ]
  in
  match earlier.stage with
  | Attending ->
      part l.welcome.replies
        (List.map
           (fun (r : D.Event.user) ->
             ( D.Text.to_string (D.Localised.get l.language r.event.title),
               Part.Response.label l r.response ))
           t.event_users)
  | Event_forms { forms } ->
      part l.welcome.answers
        (Part.Question.display l
           (D.Form.questions (Lists.to_list forms))
           answers t.user.id)
  | Profile _ ->
      part l.welcome.about (Part.Question.display l v.profile profile t.user.id)
  | Address _ ->
      part l.address.postal ((Record.Address.optional l).display address)
  | Confirm _ -> []

let stage (l : Lang.t) maps (v : Core.Welcome.view) entry (t : D.Welcome.t) =
  match t.stage with
  | Attending ->
      ( l.welcome.hello ~name:(D.Text.to_string t.user.first_name),
        p [ txt l.site.welcome ]
        :: List.map
             (fun (r : D.Event.user) ->
               section
                 (Part.Event.view l maps r.event
                 @ [
                     Part.Response.choice l ~label:l.welcome.join entry
                       t.user.id r.event;
                   ]))
             t.event_users,
        [ next l ] )
  | Event_forms { forms } ->
      ( l.welcome.questions,
        Part.Question.inputs l entry t.user.id (Lists.to_list forms),
        [ next l; back l ] )
  | Profile _ ->
      ( l.welcome.about,
        p [ txt l.welcome.about_prompt ]
        :: List.map (Part.Question.input l entry t.user.id) v.profile,
        [ next l; back l ] )
  | Address _ ->
      ( l.welcome.address,
        p [ txt l.welcome.address_prompt ] :: Record.Address.inputs l entry,
        [ next l; back l ] )
  | Confirm { answers; profile; address } ->
      ( l.welcome.confirm,
        List.concat_map
          (review l v t answers profile address)
          (D.Welcome.earlier t),
        [ send l; back l ] )

let view maps (v : Core.Welcome.view) t entry (ctx : Common.Context.t) =
  let shown = W.stage_name :: W.action_name :: W.names v.profile t in
  let n, total = D.Welcome.progress t in
  let title, body, actions = stage ctx.lang maps v entry t in
  Layout.page ~title ctx
    [
      Card.view
        [
          div
            ~a:[ Css.cls style ]
            [
              p
                ~a:[ a_user_data "progress" "" ]
                [ txt (ctx.lang.welcome.step ~step:n ~steps:total) ];
              Forms.post ~csrf:ctx.csrf
                ~action:(Path.link Path.welcome ())
                (Entry.problems ctx.lang.words entry
                @ List.map Forms.hidden
                    (List.filter
                       (fun (k, _) -> not (List.mem k shown))
                       entry.values)
                @ [ Forms.hidden (W.stage_name, W.name t) ]
                @ body
                @ [ div ~a:[ a_user_data "actions" "" ] actions ]);
            ];
        ];
    ]
