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

let next = submit ~a:[ a_user_data "primary" "" ] Next [ txt "Next" ]
let back = submit ~a:[ a_class [ "quiet" ] ] Back [ txt "Back" ]
let send = submit ~a:[ a_user_data "primary" "" ] Send [ txt "Send RSVP" ]

let review (v : Core.Welcome.view) (t : D.Welcome.t) answers profile address
    (earlier : D.Welcome.t) =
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
                [ txt "Change" ];
            ];
          Details.view rows;
        ];
    ]
  in
  match earlier.stage with
  | Attending ->
      part "Your replies"
        (List.map
           (fun (r : D.Event.user) ->
             (D.Text.to_string r.event.title, Part.Response.label r.response))
           t.event_users)
  | Event_forms { forms } ->
      part "Your answers"
        (Part.Question.display
           (D.Form.questions (Lists.to_list forms))
           answers t.user.id)
  | Profile _ ->
      part "About you" (Part.Question.display v.profile profile t.user.id)
  | Address _ -> part "Postal address" (Record.Address.optional.display address)
  | Confirm _ -> []

let stage (v : Core.Welcome.view) entry (t : D.Welcome.t) =
  match t.stage with
  | Attending ->
      ( "Hello " ^ D.Text.to_string t.user.first_name,
        p [ txt Common.Site.welcome ]
        :: List.map
             (fun (r : D.Event.user) ->
               section
                 (Part.Event.view r.event
                 @ [
                     Part.Response.choice ~label:"Will you join us?" entry
                       t.user.id r.event;
                   ]))
             t.event_users,
        [ next ] )
  | Event_forms { forms } ->
      ( "A few questions",
        Part.Question.inputs entry t.user.id (Lists.to_list forms),
        [ next; back ] )
  | Profile _ ->
      ( "About you",
        p [ txt "Anything we should know so we can look after you on the day?" ]
        :: List.map (Part.Question.input entry t.user.id) v.profile,
        [ next; back ] )
  | Address _ ->
      ( "Your address",
        p
          [
            txt
              "Optional, and shared with everyone on your invitation. It helps \
               if we want to post you anything; leave it blank to skip.";
          ]
        :: Record.Address.inputs entry,
        [ next; back ] )
  | Confirm { answers; profile; address } ->
      ( "All looking good?",
        List.concat_map
          (review v t answers profile address)
          (D.Welcome.earlier t),
        [ send; back ] )

let view (v : Core.Welcome.view) t entry (ctx : Common.Context.t) =
  let shown = W.stage_name :: W.action_name :: W.names v.profile t in
  let n, total = D.Welcome.progress t in
  let title, body, actions = stage v entry t in
  Layout.page ~title ctx
    [
      Card.view
        [
          div
            ~a:[ Css.cls style ]
            [
              p
                ~a:[ a_user_data "progress" "" ]
                [ txt (Printf.sprintf "Step %d of %d" n total) ];
              Forms.post ~csrf:ctx.csrf
                ~action:(Path.link Path.welcome ())
                (Entry.problems entry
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
