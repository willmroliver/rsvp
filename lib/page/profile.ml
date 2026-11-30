open Tyxml.Html
open Platform.Ui
module D = Domain
module Entry = Platform.Ui.Entry

type key = Address | User of D.User.id
type focus = key Platform.Ui.Panel.focus

let user focus ctx questions (((g : D.User.id D.User.t), _) as person) =
  Part.User.card ctx questions person ~key:(User g.id) ~focus
    ~action:(Path.link Path.profile_user g.id)

let address focus (h : D.Household.t) (ctx : Common.Context.t) =
  Card.view
    [
      Editable.view ~id:"address"
        ~title:(h3 [ txt ctx.lang.address.postal ])
        ~editing:(Panel.editing Address focus)
        ~values:(Wire.Address.encode_optional h.settings.address)
        (match h.settings.address with
        | None -> p [ small [ txt ctx.lang.profile.address_none ] ]
        | Some a -> p [ txt (Record.Address.lines a) ])
        (fun entry ->
          Editor.view ~words:ctx.lang.words ~csrf:ctx.csrf
            ~action:(Path.link Path.profile_address ())
            entry
            (Record.Address.inputs ctx.lang ~scope:"address" entry));
    ]

let view focus (profile : Core.Admin.profile) (ctx : Common.Context.t) =
  let h = profile.household in
  Layout.page ~title:ctx.lang.nav.details ctx
    ([ p [ txt ctx.lang.profile.prompt ] ]
    @ List.map (user focus ctx profile.questions) profile.users
    @ [ address focus h ctx ])
