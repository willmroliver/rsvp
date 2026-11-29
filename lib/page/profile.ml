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
  let shown =
    match h.settings.address with
    | None ->
        p
          [
            small
              [
                txt
                  "Not given. It's optional, but helps if we post anything to \
                   you.";
              ];
          ]
    | Some a -> p [ txt (Record.Address.lines a) ]
  in
  Card.view
    [
      Platform.Ui.Panel.view ~id:"address"
        ~title:(h3 [ txt "Postal address" ])
        ~shown
        ~action:(Path.link Path.profile_address ())
        ~key:Address ~focus Record.Address.optional h.settings.address
        ~csrf:ctx.csrf;
    ]

let view focus (profile : Core.Admin.profile) ctx =
  let h = profile.household in
  Layout.page ~title:"Your details" ctx
    ([
       p
         [
           txt
             "Keep these up to date so we can plan food, seating and anything \
              else you need.";
         ];
     ]
    @ List.map (user focus ctx profile.questions) profile.users
    @ [ address focus h ctx ])
