module D = Domain
module W = Wire.Event

let label (l : Lang.t) =
  Option.fold ~none:l.reply.waiting ~some:(function
    | D.Event.Accepted -> l.reply.accepted
    | Declined -> l.reply.declined)

let choice (l : Lang.t) ~label:text state user (e : _ D.Event.t) =
  Platform.Ui.Widget.render ~words:l.words
    ~name:(W.response_name user e.id)
    ~label:text
    ~encode:(fun r -> [ W.response_codec.encode r ])
    (Choice (List.map (fun r -> (r, label l (Some r))) D.Event.responses))
    state
