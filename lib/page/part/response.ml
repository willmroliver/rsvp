module D = Domain
module W = Wire.Event

let label =
  Option.fold ~none:"Not replied yet" ~some:(function
    | D.Event.Accepted -> "Joyfully accepts"
    | Declined -> "Regretfully declines")

let choice ~label:l state user (e : _ D.Event.t) =
  Platform.Ui.Widget.render
    ~name:(W.response_name user e.id)
    ~label:l
    ~encode:(fun r -> [ W.response_codec.encode r ])
    (Choice (List.map (fun r -> (r, label (Some r))) D.Event.responses))
    state
