open Tyxml.Html
open Html
open Html.Component

let view ctx =
  Layout.page ~title:"We're getting married" ctx
    [
      Card.view ~glass:true
        [
          Stack.view
            [
              p [ txt "We'd love you to celebrate with us." ];
              Forms.link (Path.link Path.rsvp ())
                [ txt "RSVP"; Icon.(view ArrowRight) ];
            ];
        ];
    ]
