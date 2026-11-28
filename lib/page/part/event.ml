open Tyxml.Html
module D = Domain

let view (e : _ D.Event.event) =
  [
    h2 [ txt (D.Text.to_string e.title) ];
    Html.Component.Stack.view ~gap:Small
      [
        p [ txt (Record.Event.schedule e.schedule) ];
        p [ txt (D.Text.to_string e.venue) ];
        p [ small [ txt (Record.Address.lines e.address) ] ];
      ];
  ]
  @ if e.description = "" then [] else [ p [ txt e.description ] ]
