open Tyxml.Html
open Platform.Ui
module D = Domain
module W = Wire.Welcome

let style = Css.welcome

let act ?(a = []) action content =
  button
    ~a:
      (a_button_type `Submit :: a_name W.action_name
      :: a_text_value (W.action_codec.encode action)
      :: a)
    content

let next = act ~a:[ a_user_data "primary" "" ] Next [ txt "Next" ]
let back = act ~a:[ a_class [ "quiet" ] ] Back [ txt "Back" ]
let send = act ~a:[ a_user_data "primary" "" ] Send [ txt "Send RSVP" ]

let review (v : Core.Welcome.view) (u : _ D.User.user) replies answers profile
    address stage =
  let part title rows =
    [
      section
        [
          Stack.view ~dir:Row ~spread:true
            [
              h3 [ txt title ];
              act
                ~a:[ a_class [ "quiet" ] ]
                (Change (W.name stage))
                [ txt "Change" ];
            ];
          Details.view rows;
        ];
    ]
  in
  match stage with
  | D.Welcome.Attending _ ->
      part "Your replies"
        (List.map
           (fun (e : _ D.Event.event) ->
             ( D.Text.to_string e.title,
               Option.fold ~none:""
                 ~some:(fun s -> List.assoc s Rsvp.replies)
                 (D.Rsvp.status replies u.id e.id) ))
           v.rsvp.events)
  | Event_forms _ ->
      part "Your answers"
        (Part.Question.display
           (D.Form.questions (D.Welcome.asked v.rsvp.forms u replies))
           answers u.id)
  | Profile _ -> part "About you" (Part.Question.display v.profile profile u.id)
  | Address _ -> part "Postal address" (Record.Address.optional.display address)
  | Confirm _ -> []

let stage (v : Core.Welcome.view) entry t =
  match t with
  | D.Welcome.Attending { user; events } ->
      ( "Hello " ^ D.Text.to_string user.first_name,
        p [ txt Common.Site.welcome ]
        :: List.filter_map
             (fun (e : _ D.Event.event) ->
               if List.mem e.id events then
                 Some
                   (section
                      (Part.Event.view e
                      @ [
                          Rsvp.reply ~label:"Will you join us?" entry user.id e;
                        ]))
               else None)
             v.rsvp.events,
        [ next ] )
  | Event_forms { user; replies } ->
      ( "A few questions",
        Part.Question.inputs entry user.id
          (D.Welcome.asked v.rsvp.forms user replies),
        [ next; back ] )
  | Profile { user; _ } ->
      ( "About you",
        p [ txt "Anything we should know so we can look after you on the day?" ]
        :: List.map (Part.Question.input entry user.id) v.profile,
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
  | Confirm { user; replies; answers; profile; address } ->
      ( "All looking good?",
        List.concat_map
          (review v user replies answers profile address)
          (D.Welcome.earlier v.rsvp.forms t),
        [ send; back ] )

let view (v : Core.Welcome.view) t entry (ctx : Common.Context.t) =
  let shown =
    W.stage_name :: W.action_name :: W.names v.rsvp.forms v.profile t
  in
  let n, total = D.Welcome.progress v.rsvp.forms t in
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
