open Tyxml.Html
module D = Domain

let view (e : _ D.Event.t) =
  [
    h2 [ txt (D.Text.to_string e.title) ];
    Platform.Ui.Stack.view ~gap:Small
      [
        p [ txt (Record.Event.schedule e.schedule) ];
        p [ txt (D.Text.to_string e.venue) ];
        p [ small [ txt (Record.Address.lines e.address) ] ];
      ];
  ]
  @ Option.fold ~none:[]
      ~some:(fun d -> [ p [ txt (D.Text.to_string d) ] ])
      e.description
