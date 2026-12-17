open Tyxml.Html
open Platform.Ui
module D = Domain

let reply (l : Lang.t) calendar (rows : D.Event.user list) =
  let prompt, action =
    match D.Event.replied rows with
    | [] -> (l.home.prompt, l.home.rsvp)
    | _ :: _ -> (l.home.replied, l.home.change)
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
            [ Icon.(view CalendarPlusOutline); txt l.home.calendar ];
        ];
    ]

let view calendar (rows : D.Event.user list) (ctx : Common.Context.t) =
  Layout.page ~title:Common.Site.title ctx
    ([
       Part.Art.view ~alt:ctx.lang.home.house House;
       p [ txt ctx.lang.site.invitation ];
     ]
    @
    match rows with
    | [] -> [ Card.view [ p [ txt ctx.lang.home.pending ] ] ]
    | _ :: _ ->
        List.map
          (fun (r : D.Event.user) ->
            Card.view (Part.Event.view ctx.lang ctx.maps r.event))
          rows
        @ [ reply ctx.lang calendar rows ])
