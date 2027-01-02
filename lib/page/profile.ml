open Tyxml.Html
open Platform.Ui

type key = Address | User of Domain.User.id
type focus = key Panel.focus

let user focus (ctx : Common.Context.t) questions
    (((g : Domain.User.t), _) as person) =
  Part.User.card ctx questions person ~key:(User g.id) ~focus
    ~fields:
      (Option.fold ~none:[]
         ~some:(fun (me : Domain.User.t) ->
           Domain.User.editable ~editor:me.id g)
         ctx.user)
    ~action:(Path.link Path.profile_user g.id)

let address focus (h : Domain.Household.t) (ctx : Common.Context.t) =
  Card.view
    [
      Editable.view ~id:"address"
        ~title:(h3 [ txt ctx.lang.address.postal ])
        ~editing:(Panel.editing Address focus)
        ~values:(Wire.Address.encode_optional h.settings.address)
        (match h.settings.address with
        | None -> p [ small [ txt ctx.lang.profile.address_not_given ] ]
        | Some a -> p [ txt (Record.Address.lines a) ])
        (fun entry ->
          Editor.view ~words:ctx.lang.words ~csrf:ctx.csrf
            ~action:(Path.link Path.profile_address ())
            entry
            (Record.Address.inputs ctx.lang ~scope:"address" entry));
    ]

let view focus (profile : Core.Profile.view) (ctx : Common.Context.t) =
  let h = profile.household in
  Layout.page ~title:ctx.lang.nav.your_details ctx
    ([ p [ txt ctx.lang.profile.keep_up_to_date ] ]
    @ List.map (user focus ctx profile.questions) profile.users
    @ [ address focus h ctx ])
