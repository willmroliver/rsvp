open Tyxml.Html
open Platform.Ui
module D = Domain

let reply (rows : D.Event.user list) =
  let prompt, action =
    match D.Event.replied rows with
    | [] -> ("Please let us know if you can make it.", "RSVP")
    | _ :: _ ->
        ( "Thank you for replying. You can change your answers at any time.",
          "Change your RSVP" )
  in
  Card.view
    [
      Stack.view
        [
          p [ txt prompt ];
          Forms.button_link (Path.link Path.responses ())
            [ txt action; Icon.(view ArrowRight) ];
        ];
    ]

let view (rows : D.Event.user list) ctx =
  Layout.page ~title:Common.Site.title ctx
    ([ p [ txt Common.Site.invitation ] ]
    @
    match rows with
    | [] ->
        [
          Card.view
            [ p [ txt "Your invitation details will appear here soon." ] ];
        ]
    | _ :: _ ->
        List.map
          (fun (r : D.Event.user) -> Card.view (Part.Event.view r.event))
          rows
        @ [ reply rows ])
