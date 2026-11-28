open Tyxml.Html
open Html
open Component
module D = Domain
module Entry = Common.Entry

type key = Address | Guest of D.Guest.id
type focus = key Part.Panel.focus

let guest focus ctx profile (g : D.Guest.id D.Guest.guest) =
  Part.Guest.card ctx profile g ~key:(Guest g.id) ~focus
    ~action:(Path.link Path.profile_guest g.id)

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
      Part.Panel.view ~id:"address"
        ~title:(h3 [ txt "Postal address" ])
        ~shown
        ~action:(Path.link Path.profile_address ())
        ~key:Address ~focus Record.Address.optional h.settings.address ctx;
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
    @ List.map (guest focus ctx profile) (Proof.Lists.to_list h.guests)
    @ [ address focus h ctx ])
