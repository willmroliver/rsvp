let label (l : Lang.t) =
  Option.fold ~none:l.reply.not_replied_yet ~some:(function
    | Domain.Event.Accepted -> l.reply.joyfully_accepts
    | Declined -> l.reply.regretfully_declines)

let choice (l : Lang.t) ~label:text state user (e : _ Domain.Event.t) =
  Platform.Ui.Widget.render ~words:l.words
    ~name:(Wire.Event.response_name user e.id)
    ~label:text
    ~encode:(fun r -> [ Wire.Event.response_codec.encode r ])
    (Choice (List.map (fun r -> (r, label l (Some r))) Domain.Event.responses))
    state
