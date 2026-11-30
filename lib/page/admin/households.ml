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

let list page (ctx : Common.Context.t) =
  Layout.admin ~title:ctx.lang.nav.guests
    ~actions:
      [
        Forms.button_link
          (Path.link Path.admin_household_new ())
          [ Icon.(view Plus); txt ctx.lang.households.add ];
      ]
    ctx
    [
      Table.view ~empty:ctx.lang.households.empty
        ~headers:
          [
            ctx.lang.households.household;
            ctx.lang.nav.guests;
            ctx.lang.household.seats;
          ]
        ~row:(fun (h : D.Household.t) ->
          [
            [
              Forms.link
                (Path.link Path.admin_household h.id)
                [ txt (Record.Household.title h) ];
            ];
            [ txt (Record.Household.names h.users) ];
            [ txt (Record.Household.seats ctx.lang h) ];
          ])
        page.Platform.Service.Listing.items;
      Platform.Ui.Pager.view ~words:ctx.lang.words
        (Path.link Path.admin_households ())
        page;
    ]

let create state (ctx : Common.Context.t) =
  Layout.admin ~title:ctx.lang.households.add ctx
    [
      Card.view
        [
          Platform.Ui.Editor.view ~words:ctx.lang.words
            ~action:(Path.link Path.admin_households ())
            state
            (Record.User.inputs ctx.lang state)
            ~csrf:ctx.csrf;
        ];
    ]

let household focus (h : D.Household.t) (ctx : Common.Context.t) =
  Card.view
    [
      Editable.view ~id:"household"
        ~title:(h2 [ txt ctx.lang.households.household ])
        ~editing:(Panel.editing Settings focus)
        ~values:(Wire.Household.encode h.settings)
        (Details.view
           (Record.Household.display ctx.lang h.settings
           @ [ Record.Address.summary ctx.lang h.settings.address ]))
        (fun entry ->
          Editor.view ~words:ctx.lang.words ~csrf:ctx.csrf
            ~action:(Path.link Path.admin_household h.id)
            ~delete:
              (Delete.make ~id:"household"
                 (Path.link Path.admin_household_delete h.id))
            entry
            (Record.Household.inputs ctx.lang ~scope:"household" entry
            @ Record.Address.inputs ctx.lang ~scope:"household" entry));
    ]

let invitations (v : Core.Admin.household) (ctx : Common.Context.t) =
  Card.view
    [
      h2 [ txt ctx.lang.households.invitations ];
      (match v.events with
      | [] ->
          p
            [
              txt (ctx.lang.households.no_events ^ " ");
              Forms.link
                (Path.link Path.admin_events ())
                [ txt ctx.lang.nav.events ];
              txt ".";
            ]
      | events ->
          Forms.form ~csrf:ctx.csrf
            ~action:
              (Path.link Path.admin_household_invitations v.profile.household.id)
            ~submit:[ txt ctx.lang.households.save_invitations ]
            [
              (let value = Wire.Event.id_codec.encode in
               Choices.view ~kind:`Checkbox ~name:Wire.Household.invited
                 ~id:"invitations" ~legend:ctx.lang.households.invited_to
                 ~chosen:(List.map value v.invited)
                 (List.map
                    (fun (e : _ D.Event.t) ->
                      ( value e.id,
                        D.Text.to_string
                          (D.Localised.get ctx.lang.language e.title) ))
                    events));
            ]);
    ]

let scope_inputs (lang : Lang.t) h ?except links ~scope entry =
  [
    Platform.Ui.Widget.render ~words:lang.words ~scope ~name:Wire.Auth.users
      ~label:lang.households.users
      ~encode:(List.map Wire.User.id_codec.encode)
      (Checks
         ( List.map
             (fun (u : _ D.User.t) -> (u.id, D.User.full_name u))
             (D.Auth.unlinked h ?except links),
           Fun.id ))
      entry;
  ]

let link sign_in focus (ctx : Common.Context.t) h links
    (l : D.Auth.id D.Auth.link) =
  let id = "link-" ^ Wire.Auth.id_codec.encode l.id in
  let url = sign_in l.id in
  Editable.view ~id
    ~editing:(Panel.editing (Link l.id) focus)
    ~values:(Wire.Auth.encode l)
    (div
       ([
          Details.view
            [ (ctx.lang.households.users, Record.Household.names l.users) ];
          Copy.view ~words:ctx.lang.words ~id:(id ^ "-url")
            ~label:ctx.lang.households.sign_in_link url;
        ]
       @ Option.to_list
           (Qr.view ~words:ctx.lang.words ~label:ctx.lang.households.qr
              ~file:(id ^ ".svg") url)))
    (fun entry ->
      Editor.view ~words:ctx.lang.words ~csrf:ctx.csrf
        ~action:(Path.link Path.admin_link l.id)
        ~delete:(Delete.make ~id (Path.link Path.admin_link_delete l.id))
        entry
        (scope_inputs ctx.lang h ~except:l links ~scope:id entry))

let links sign_in focus (v : Core.Admin.household) (ctx : Common.Context.t) =
  let h = v.profile.household in
  let free = D.Auth.unlinked h v.links in
  let entry =
    Option.value
      (Platform.Ui.Panel.editing New_link focus)
      ~default:
        (Entry.of_values
           (List.map
              (fun (u : _ D.User.t) ->
                (Wire.Auth.users, Wire.User.id_codec.encode u.id))
              free))
  in
  Card.view
    ([ h2 [ txt ctx.lang.households.links ] ]
    @ List.map (link sign_in focus ctx h v.links) v.links
    @ (match v.links with
      | [] -> []
      | _ :: _ ->
          [
            Forms.button_form ~csrf:ctx.csrf
              ~action:(Path.link Path.admin_household_links_email h.id)
              ~a:[ a_class [ "quiet" ] ]
              [ txt ctx.lang.households.email_links ];
          ])
    @ [
        hr ();
        h3 [ txt ctx.lang.households.new_link ];
        (if free = [] then p [ txt ctx.lang.households.all_linked ]
         else
           Platform.Ui.Editor.view ~words:ctx.lang.words
             ~submit:ctx.lang.households.create_link
             ~action:(Path.link Path.admin_household_links h.id)
             entry
             (scope_inputs ctx.lang h v.links ~scope:"new-link" entry)
             ~csrf:ctx.csrf);
      ])

let user focus (ctx : Common.Context.t) questions
    (((g : D.User.id D.User.t), _) as person) =
  let switch path label =
    [
      Forms.button_form ~csrf:ctx.csrf ~action:(Path.link path g.id)
        ~a:[ a_class [ "quiet" ] ]
        [ txt label ];
    ]
  in
  Part.User.card ctx questions person ~key:(User g.id) ~focus
    ~controls:
      (match (ctx.user, g.admin) with
      | Some me, _ when me.id = g.id -> []
      | _, true ->
          switch Path.admin_user_demote ctx.lang.households.demote
          @ switch Path.admin_user_passkeys_delete
              ctx.lang.households.reset_passkeys
      | _, false -> switch Path.admin_user_promote ctx.lang.households.promote)
    ~delete:
      (Platform.Ui.Delete.make ~id:(Part.User.anchor g)
         (Path.link Path.admin_user_delete g.id))
    ~action:(Path.link Path.admin_user g.id)

let joining focus (h : D.Household.t) (ctx : Common.Context.t) =
  Card.view
    [
      h3 [ txt ctx.lang.households.join ];
      (if D.Household.full h then p [ txt ctx.lang.households.full ]
       else
         let entry =
           Option.value
             (Panel.editing Joining focus)
             ~default:(Entry.of_values Wire.User.defaults)
         in
         Platform.Ui.Editor.view ~words:ctx.lang.words
           ~action:(Path.link Path.admin_household_users h.id)
           entry
           (Record.User.inputs ctx.lang ~scope:"joining" entry)
           ~csrf:ctx.csrf);
    ]

let view sign_in focus (v : Core.Admin.household) (ctx : Common.Context.t) =
  let h = v.profile.household in
  Layout.admin ~title:(Record.Household.title h) ctx
    ([
       household focus h ctx;
       invitations v ctx;
       links sign_in focus v ctx;
       h2
         [
           txt
             (ctx.lang.households.guests
                ~seats:(Record.Household.seats ctx.lang h));
         ];
     ]
    @ List.map (user focus ctx v.profile.questions) v.profile.users
    @ [ joining focus h ctx ])
