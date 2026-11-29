open Tyxml.Html
module D = Domain

let view (l : Lang.t) (e : _ D.Event.t) =
  [
    h2 [ txt (D.Text.to_string (D.Localised.get l.language e.title)) ];
    Platform.Ui.Stack.view ~gap:Small
      [
        p [ txt (Record.Event.schedule l e.schedule) ];
        p [ txt (D.Text.to_string e.venue) ];
        p [ small [ txt (Record.Address.lines e.address) ] ];
      ];
  ]
  @ Option.fold ~none:[]
      ~some:(fun d ->
        [ p [ txt (D.Text.to_string (D.Localised.get l.language d)) ] ])
      e.description
