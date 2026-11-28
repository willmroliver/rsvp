open Tyxml.Html
open Platform.Ui
module D = Domain
module W = Wire.Welcome
module Lists = Platform.Proof.Lists

let style = Css.welcome

let names (h : D.Household.t) =
  match
    List.rev_map
      (fun (u : _ D.User.user) -> D.Text.to_string u.first_name)
      (Lists.to_list h.users)
  with
  | [] -> ""
  | [ one ] -> one
  | last :: rest -> String.concat ", " (List.rev rest) ^ " & " ^ last

let person (h : D.Household.t) id =
  Option.map
    (fun (u : _ D.User.user) -> D.Text.to_string u.first_name)
    (if D.Household.solo h then None else D.Household.user h id)

let go ?(a = []) direction content =
  button
    ~a:
      (a_button_type `Submit :: a_name W.go_name
      :: a_text_value (W.go_codec.encode direction)
      :: a)
    content

let next label = go ~a:[ a_user_data "primary" "" ] Next [ txt label ]
let back = go ~a:[ a_class [ "quiet" ] ] Back [ txt "Back" ]
let change step = go ~a:[ a_class [ "quiet" ] ] (To step) [ txt "Change" ]

let coming (v : Core.Welcome.view) responses user =
  List.filter
    (fun (e : _ D.Event.event) ->
      List.exists
        (fun (r : D.Rsvp.response) ->
          r.user = user && r.event = e.id && r.status = Coming
          && D.Form.asked_at e.id v.rsvp.forms <> [])
        responses)
    v.rsvp.events

let review (v : Core.Welcome.view) fields =
  let h = v.rsvp.household in
  match W.parse h v.rsvp.forms v.profile fields with
  | Error _ -> []
  | Ok (submission, profiles, address) ->
      let user (u : _ D.User.user) =
        let replies =
          List.map
            (fun (e : _ D.Event.event) ->
              ( D.Text.to_string e.title,
                List.find_map
                  (fun (r : D.Rsvp.response) ->
                    if r.user = u.id && r.event = e.id then
                      List.assoc_opt r.status Rsvp.replies
                    else None)
                  submission.responses
                |> Option.value ~default:"" ))
            v.rsvp.events
        in
        let answers =
          Part.Question.display
            (W.asked v.rsvp.forms submission.responses u.id)
            submission.answers u.id
        in
        let about =
          Part.Question.display v.profile
            (Option.value ~default:[] (List.assoc_opt u.id profiles))
            u.id
        in
        section
          [
            Stack.view ~dir:Row ~spread:true
              [ h3 [ txt (D.User.full_name u) ]; change (Attending u.id) ];
            Details.view (replies @ answers @ about);
          ]
      in
      List.map user (Lists.to_list h.users)
      @ [
          section
            [
              Stack.view ~dir:Row ~spread:true
                [ h3 [ txt "Postal address" ]; change Address ];
              Details.view (Record.Address.optional.display address);
            ];
        ]

let step (v : Core.Welcome.view) entry =
  let h = v.rsvp.household in
  let fields = entry.Entry.values in
  let named id you them = Option.fold ~none:you ~some:them (person h id) in
  function
  | D.Welcome.Greeting ->
      ( Common.Site.title,
        [ h2 [ txt ("Hello " ^ names h) ]; p [ txt Common.Site.welcome ] ],
        [ next "Let's begin" ] )
  | Attending u ->
      ( named u "Will you join us?" (fun n -> "Will " ^ n ^ " join us?"),
        List.concat_map
          (fun e ->
            [
              section
                (Part.Event.view e
                @ [ Rsvp.reply ~label:"Your reply" entry u e ]);
            ])
          v.rsvp.events,
        [ next "Next"; back ] )
  | Asking u ->
      ( named u "A few questions" (fun n -> "A few questions for " ^ n),
        List.map
          (fun (e : _ D.Event.event) ->
            section
              (h2 [ txt (D.Text.to_string e.title) ]
              :: Part.Question.inputs entry u
                   (D.Form.owned (Event e.id) v.rsvp.forms)))
          (coming v (W.responses h fields) u),
        [ next "Next"; back ] )
  | About u ->
      ( named u "About you" (fun n -> "About " ^ n),
        p [ txt "Anything we should know so we can look after you on the day?" ]
        :: List.map (Part.Question.input entry u) v.profile,
        [ next "Next"; back ] )
  | Address ->
      ( "Your address",
        p
          [
            txt
              "Optional, but it helps if we want to post you anything. Leave \
               it blank to skip.";
          ]
        :: Record.Address.inputs entry,
        [ next "Next"; back ] )
  | Review ->
      ( "All looking good?",
        review v fields,
        [ go ~a:[ a_user_data "primary" "" ] Send [ txt "Send RSVP" ]; back ] )

let view (v : Core.Welcome.view) at entry (ctx : Common.Context.t) =
  let h = v.rsvp.household in
  let fields = entry.Entry.values in
  let steps = D.Welcome.expected h v.rsvp.forms (W.responses h fields) in
  let shown =
    W.step_name :: W.go_name :: W.names h v.rsvp.forms v.profile fields at
  in
  let title, body, actions = step v entry at in
  Layout.page ~title ctx
    [
      Card.view
        [
          div
            ~a:[ Css.cls style ]
            [
              (match (at, D.Welcome.position at steps) with
              | Greeting, _ | _, None -> txt ""
              | _, Some n ->
                  p
                    ~a:[ a_user_data "progress" "" ]
                    [
                      txt
                        (Printf.sprintf "Step %d of %d" (n - 1)
                           (List.length steps - 1));
                    ]);
              Forms.post ~csrf:ctx.csrf
                ~action:(Path.link Path.welcome ())
                (Entry.problems entry
                @ List.map Forms.hidden
                    (List.filter (fun (k, _) -> not (List.mem k shown)) fields)
                @ [ Forms.hidden (W.step_name, W.step_codec.encode at) ]
                @ body
                @ [ div ~a:[ a_user_data "actions" "" ] actions ]);
            ];
        ];
    ]
