open Tyxml.Html
open Html
open Component

let reply (v : Core.Rsvp.view) =
  let prompt, action =
    match v.responses with
    | [] -> ("Please let us know if you can make it.", "RSVP")
    | _ ->
        ( "Thank you for replying. You can change your answers at any time.",
          "Change your RSVP" )
  in
  Card.view
    [
      Stack.view
        [
          p [ txt prompt ];
          Forms.button_link (Path.link Path.rsvp ())
            [ txt action; Icon.(view ArrowRight) ];
        ];
    ]

let view (v : Core.Rsvp.view) ctx =
  Layout.page ~title:Common.Site.title ctx
    ([ p [ txt Common.Site.invitation ] ]
    @
    match v.household.invited with
    | [] ->
        [
          Card.view
            [ p [ txt "Your invitation details will appear here soon." ] ];
        ]
    | _ ->
        List.map (fun e -> Card.view (Part.Event.view e)) v.events @ [ reply v ]
    )
