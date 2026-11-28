open Tyxml.Html
open Platform.Ui
module D = Domain
module Entry = Platform.Ui.Entry

type key =
  | Settings
  | User of D.User.id
  | Joining
  | New_link
  | Link of D.Auth.id

type focus = key Platform.Ui.Panel.focus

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
        page.Platform.Service.Listing.items;
      Platform.Ui.Pager.view (Path.link Path.admin_households ()) page;
    ]

let create state ctx =
  Layout.admin ~title:"Add guest" ctx
    [
      Card.view
        [
          Platform.Ui.Editor.view
            ~action:(Path.link Path.admin_households ())
            state (Record.User.inputs state) ~csrf:ctx.csrf;
        ];
    ]

let settings =
  Platform.Ui.Section.(
    Record.Household.section
    ++ map (fun (s : D.Household.settings) -> s.address) Record.Address.optional)

let household focus (h : D.Household.t) (ctx : Common.Context.t) =
  Card.view
    [
      Platform.Ui.Panel.view ~id:"household" ~key:Settings ~focus
        ~title:(h2 [ txt "Household" ])
        ~delete:
          (Platform.Ui.Delete.make ~id:"household"
             (Path.link Path.admin_household_delete h.id))
        ~action:(Path.link Path.admin_household h.id)
        settings h.settings ~csrf:ctx.csrf;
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

let scope_inputs h ?except links ~scope entry =
  [
    Platform.Ui.Widget.render ~scope ~name:Wire.Auth.users ~label:"For"
      ~encode:(List.map Wire.User.id_codec.encode)
      (Checks
         ( List.map
             (fun (u : _ D.User.user) -> (u.id, D.User.full_name u))
             (D.Auth.unlinked h ?except links),
           Fun.id ))
      entry;
  ]

let names (h : D.Household.t) users =
  List.filter_map
    (fun u -> Option.map D.User.full_name (D.Household.user h u))
    users
  |> String.concat ", "

let copy id url =
  Stack.view ~dir:Row ~gap:Small
    [
      input
        ~a:
          [
            a_input_type `Text;
            a_readonly ();
            a_value url;
            a_id id;
            a_aria "label" [ "Sign-in link" ];
          ]
        ();
      button
        ~a:
          [
            a_button_type `Button;
            a_class [ "quiet" ];
            a_user_data "copy-from" id;
          ]
        [ txt "Copy" ];
    ]

let link focus (ctx : Common.Context.t) h links (l : D.Auth.id D.Auth.link) =
  let id = "link-" ^ Wire.Auth.id_codec.encode l.id in
  let section : D.Auth.id D.Auth.link Platform.Ui.Section.t =
    {
      display = (fun l -> [ ("For", names h l.users) ]);
      prefill = Wire.Auth.encode;
      inputs = (fun _ -> scope_inputs h ~except:l links);
    }
  in
  Platform.Ui.Panel.view ~id ~key:(Link l.id) ~focus
    ~shown:
      (let url = ctx.sign_in l.id in
       div
         ([ Details.view (section.display l); copy (id ^ "-url") url ]
         @ Option.to_list
             (Qr.view ~label:"QR code for this sign-in link" ~file:(id ^ ".svg")
                url)))
    ~delete:
      (Platform.Ui.Delete.make ~id (Path.link Path.admin_link_delete l.id))
    ~action:(Path.link Path.admin_link l.id)
    section l ~csrf:ctx.csrf

let links focus (v : Core.Admin.household) ctx =
  let h = v.profile.household in
  let free = D.Auth.unlinked h v.links in
  let entry =
    Option.value
      (Platform.Ui.Panel.editing New_link focus)
      ~default:
        (Entry.of_values
           (List.map
              (fun (u : _ D.User.user) ->
                (Wire.Auth.users, Wire.User.id_codec.encode u.id))
              free))
  in
  Card.view
    ([ h2 [ txt "Sign-in links" ] ]
    @ List.map (link focus ctx h v.links) v.links
    @ [
        hr ();
        h3 [ txt "New link" ];
        (if free = [] then p [ txt "Everyone here already has a link." ]
         else
           Platform.Ui.Editor.view ~submit:"Create link"
             ~action:(Path.link Path.admin_household_links h.id)
             entry
             (scope_inputs h v.links ~scope:"new-link" entry)
             ~csrf:ctx.csrf);
      ])

let user focus ctx p (g : D.User.id D.User.user) =
  Part.User.card ctx p g ~key:(User g.id) ~focus
    ~delete:
      (Platform.Ui.Delete.make ~id:(Part.User.anchor g)
         (Path.link Path.admin_user_delete g.id))
    ~action:(Path.link Path.admin_user g.id)

let joining focus (h : D.Household.t) (ctx : Common.Context.t) =
  Card.view
    [
      h3 [ txt "Add to household" ];
      (if D.Household.full h then
         p
           [
             txt "Every seat is taken. Add a seat above to invite someone else.";
           ]
       else
         let entry = Platform.Ui.Panel.entry Joining focus in
         Platform.Ui.Editor.view
           ~action:(Path.link Path.admin_household_users h.id)
           entry
           (Record.User.inputs ~scope:"joining" entry)
           ~csrf:ctx.csrf);
    ]

let view focus (v : Core.Admin.household) ctx =
  let h = v.profile.household in
  Layout.admin ~title:(Record.Household.title h) ctx
    ([
       household focus h ctx;
       invitations v ctx;
       links focus v ctx;
       h2 [ txt ("Guests, " ^ Record.Household.seats h) ];
     ]
    @ List.map (user focus ctx v.profile) (Platform.Proof.Lists.to_list h.users)
    @ [ joining focus h ctx ])
