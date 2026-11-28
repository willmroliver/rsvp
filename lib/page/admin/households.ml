open Tyxml.Html
open Html
open Component
module D = Domain
module Entry = Common.Entry

type key = Settings | Guest of D.Guest.id | Joining
type focus = key Part.Panel.focus

let list page ctx =
  Layout.admin ~title:"Guests"
    ~actions:
      [
        Forms.button_link
          (Path.link Path.admin_household_new ())
          [ Icon.(view Plus); txt "Add guest" ];
      ]
    ctx
    [
      Table.view ~empty:"No guests yet"
        ~headers:[ "Household"; "Guests"; "Seats" ]
        ~row:(fun (h : D.Household.t) ->
          [
            [
              Forms.link
                (Path.link Path.admin_household h.id)
                [ txt (Record.Household.title h) ];
            ];
            [ txt (Record.Household.names h) ];
            [ txt (Record.Household.seats h) ];
          ])
        page.Core.Common.Listing.items;
      Common.Pager.view (Path.link Path.admin_households ()) page;
    ]

let create state ctx =
  Layout.admin ~title:"Add guest" ctx
    [
      Card.view
        [
          Part.Editor.view
            ~action:(Path.link Path.admin_households ())
            state
            (Record.Guest.inputs state)
            ctx;
        ];
    ]

let settings =
  Common.Section.(
    Record.Household.section
    ++ map (fun (s : D.Household.settings) -> s.address) Record.Address.optional)

let household focus (h : D.Household.t) ctx =
  Card.view
    [
      Part.Panel.view ~id:"household" ~key:Settings ~focus
        ~title:(h2 [ txt "Household" ])
        ~delete:
          (Part.Delete.make ~id:"household"
             (Path.link Path.admin_household_delete h.id))
        ~action:(Path.link Path.admin_household h.id)
        settings h.settings ctx;
    ]

let invitations (v : Core.Admin.household) (ctx : Common.Context.t) =
  Card.view
    [
      h2 [ txt "Invitations" ];
      (match v.events with
      | [] ->
          p
            [
              txt "No events yet. Add them under ";
              Forms.link (Path.link Path.admin_events ()) [ txt "Events" ];
              txt ".";
            ]
      | events ->
          Forms.form ~csrf:ctx.csrf
            ~action:
              (Path.link Path.admin_household_invitations v.profile.household.id)
            ~submit:[ txt "Save invitations" ]
            [
              (let value = Wire.Event.id_codec.encode in
               Choices.view ~kind:`Checkbox ~name:Wire.Household.invited
                 ~id:"invitations" ~legend:"Invited to"
                 ~chosen:(List.map value v.profile.household.invited)
                 (List.map
                    (fun (e : _ D.Event.event) ->
                      (value e.id, D.Text.to_string e.title))
                    events));
            ]);
    ]

let guest focus ctx p (g : D.Guest.id D.Guest.guest) =
  Part.Guest.card ctx p g ~key:(Guest g.id) ~focus
    ~delete:
      (Part.Delete.make ~id:(Part.Guest.anchor g)
         (Path.link Path.admin_guest_delete g.id))
    ~action:(Path.link Path.admin_guest g.id)

let joining focus (h : D.Household.t) ctx =
  Card.view
    [
      h3 [ txt "Add to household" ];
      (if D.Household.full h then
         p
           [
             txt "Every seat is taken. Add a seat above to invite someone else.";
           ]
       else
         let entry = Part.Panel.entry Joining focus in
         Part.Editor.view
           ~action:(Path.link Path.admin_household_guests h.id)
           entry
           (Record.Guest.inputs ~scope:"joining" entry)
           ctx);
    ]

let view focus (v : Core.Admin.household) ctx =
  let h = v.profile.household in
  Layout.admin ~title:(Record.Household.title h) ctx
    ([
       household focus h ctx;
       invitations v ctx;
       h2 [ txt ("Guests, " ^ Record.Household.seats h) ];
     ]
    @ List.map (guest focus ctx v.profile) (Proof.Lists.to_list h.guests)
    @ [ joining focus h ctx ])
