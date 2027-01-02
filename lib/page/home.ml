open Tyxml.Html
open Platform.Ui

let reply (l : Lang.t) calendar (event_users : Domain.Event.user list) =
  let prompt, action =
    match Domain.Event.replied event_users with
    | [] -> (l.home.let_us_know, l.home.rsvp)
    | _ :: _ -> (l.home.thanks_for_replying, l.home.change_your_rsvp)
  in
  Card.view
    [
      Stack.view
        [
          p [ txt prompt ];
          Forms.button_link
            (Path.link Path.responses ())
            [ txt action; Icon.(view ArrowRight) ];
          a
            ~a:
              [
                a_href (calendar l.language);
                a_class [ Forms.Class.button; Forms.Class.quiet ];
              ]
            [ Icon.(view CalendarPlusOutline); txt l.home.add_all_to_calendar ];
        ];
    ]

let style = Css.home

let view calendar countdown (event_users : Domain.Event.user list)
    (ctx : Common.Context.t) =
  Layout.page ~title:ctx.lang.home.getting_married
    ~intro:
      [
        div
          ~a:[ Css.cls style ]
          (p [ txt ctx.lang.home.want_you_there ]
          :: Option.fold ~none:[]
               ~some:(fun days ->
                 [
                   p
                     ~a:[ a_user_data "countdown" "" ]
                     [ txt (ctx.lang.home.days_to_go ~days) ];
                 ])
               countdown);
      ]
    ctx
    (Part.Art.view ~alt:ctx.lang.home.house_photo House
    ::
    (match event_users with
    | [] -> [ Card.view [ p [ txt ctx.lang.home.details_coming_soon ] ] ]
    | _ :: _ ->
        List.map
          (fun (r : Domain.Event.user) ->
            Card.view (Part.Event.view ctx.lang ctx.maps r.event))
          event_users
        @ [ reply ctx.lang calendar event_users ]))
