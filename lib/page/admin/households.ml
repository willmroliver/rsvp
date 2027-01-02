open Tyxml.Html
open Platform.Ui

type key =
  | Settings
  | User of Domain.User.id
  | Joining
  | New_link
  | Link of Domain.Auth.id

type focus = key Panel.focus

let tally (l : Lang.t) invited =
  List.filter_map
    (fun (response, n) ->
      Option.map
        (fun count ->
          span
            ~a:
              [
                Css.cls Css.households_tally;
                a_role [ "img" ];
                a_aria "label"
                  [
                    l.responses.tally
                      ~status:(Responses.status l response)
                      ~count:(Proof.Ints.Positive.to_int count);
                  ];
              ]
            [
              Icon.view
                (match response with
                | Some Domain.Event.Accepted -> Check
                | Some Declined -> Close
                | None -> ClockOutline);
              txt (string_of_int n);
            ])
        (Proof.Ints.Positive.of_int n))
    (Domain.Event.tally invited)

let invitation entry (l : Lang.t) events =
  div
    ~a:[ Css.cls Css.households_invitation ]
    ([
       Widget.render ~words:l.words ~name:Wire.Event.tag
         ~label:l.households.event
         ~encode:(fun id -> [ Wire.Event.id_codec.encode id ])
         (Segments
            (List.map
               (fun (e : _ Domain.Event.t) ->
                 (e.id, Domain.Text.local l.language e.title))
               events))
         entry;
       Stack.view ~dir:Row ~gap:Small
         [
           button
             ~a:[ a_button_type `Submit; a_user_data "primary" "" ]
             [ txt l.households.invite ];
           Delete.confirm ~impact:l.households.uninvite_drops_replies
             ~id:"uninvite"
             (button
                ~a:
                  [
                    a_button_type `Submit;
                    a_formaction
                      (Path.to_string
                         (Path.link Path.admin_invitations_delete ()));
                    a_class [ Forms.Class.danger ];
                  ]
                [ Icon.(view TrashCanOutline); txt l.households.uninvite ]);
         ];
     ]
    @ Field.error Wire.Household.chosen
        (Option.map
           (Widget.message l.words (Checks []))
           (Entry.reason entry Wire.Household.chosen)))

let list entry (v : Core.Admin.Households.listing) (ctx : Common.Context.t) =
  let l = ctx.lang in
  let page = v.households in
  let chosen = Entry.values entry Wire.Household.chosen in
  let checkbox (h : Domain.Household.t) =
    let value = Wire.Household.id_codec.encode h.id in
    input
      ~a:
        ([
           a_input_type `Checkbox;
           a_name Wire.Household.chosen;
           a_value value;
           a_aria "label"
             [ l.households.select ~name:(Record.Household.title h) ];
         ]
        @ if List.mem value chosen then [ a_checked () ] else [])
      ()
  in
  let table select =
    Table.view ~empty:l.households.no_guests_yet
      ~headers:
        (Option.fold ~none:[] ~some:(Fun.const [ "" ]) select
        @ [ l.households.household; l.nav.guests ]
        @ List.map
            (fun (e : _ Domain.Event.t) -> Domain.Text.local l.language e.title)
            v.events)
      ~row:(fun (r : Core.Admin.Households.row) ->
        let h = r.household in
        Option.fold ~none:[] ~some:(fun select -> [ [ select h ] ]) select
        @ [
            [
              Forms.link
                (Path.link Path.admin_household h.id)
                [ txt (Record.Household.title h) ];
            ];
            [ txt (Record.Household.names h.users) ];
          ]
        @ List.map (fun (_, invited) -> tally l invited) r.invitations)
      page.items
  in
  Layout.admin ~title:l.nav.guests
    ~actions:
      [
        Forms.button_link
          (Path.link Path.admin_household_new ())
          [ Icon.(view Plus); txt l.households.add_guest ];
      ]
    ctx
    [
      (match v.events with
      | [] -> table None
      | events ->
          Forms.post ~csrf:ctx.csrf
            ~action:(Path.link Path.admin_invitations ())
            (Entry.problems l.words entry
            @ List.map Forms.hidden (Encoding.Listing.encode page.args)
            @ [ invitation entry l events; table (Some checkbox) ]));
      Pager.view ~words:l.words (Path.link Path.admin_households ()) page;
    ]

let create state (ctx : Common.Context.t) =
  Layout.admin ~title:ctx.lang.households.add_guest
    ~crumbs:[ (ctx.lang.nav.guests, Path.link Path.admin_households ()) ]
    ctx
    [
      Card.view
        [
          Editor.view ~words:ctx.lang.words
            ~action:(Path.link Path.admin_households ())
            state
            (Record.User.inputs ctx.lang state)
            ~csrf:ctx.csrf;
        ];
    ]

let household focus (h : Domain.Household.t) (ctx : Common.Context.t) =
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

let invitations (v : Core.Admin.Households.view) (ctx : Common.Context.t) =
  Card.view
    [
      h2 [ txt ctx.lang.households.invitations ];
      (match v.events with
      | [] ->
          p
            [
              txt (ctx.lang.households.no_events_yet ^ " ");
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
               Choices.view ~look:Switches ~kind:`Checkbox
                 ~name:Wire.Household.invited ~id:"invitations"
                 ~legend:ctx.lang.households.invited_to
                 ~chosen:(List.map value v.invited)
                 (List.map
                    (fun (e : _ Domain.Event.t) ->
                      (value e.id, Domain.Text.local ctx.lang.language e.title))
                    events));
            ]);
    ]

let scope_inputs (lang : Lang.t) h ?except links ~scope entry =
  [
    Widget.render ~words:lang.words ~scope ~name:Wire.Auth.users
      ~label:lang.households.link_is_for
      ~encode:(List.map Wire.User.id_codec.encode)
      (Checks
         (List.map
            (fun (u : Domain.User.t) -> (u.id, Domain.User.full_name u))
            (Domain.Auth.unlinked h ?except links)))
      entry;
  ]

let link sign_in focus (ctx : Common.Context.t) h links
    (l : Domain.Auth.(id link)) =
  let id = "link-" ^ Wire.Auth.id_codec.encode l.id in
  let url = sign_in l.id in
  Editable.view ~id
    ~editing:(Panel.editing (Link l.id) focus)
    ~values:(Wire.Auth.encode l)
    (div
       ([
          Details.view
            [
              (ctx.lang.households.link_is_for, Record.Household.names l.users);
            ];
          Copy.view ~words:ctx.lang.words ~id:(id ^ "-url")
            ~label:ctx.lang.households.sign_in_link url;
        ]
       @ Option.to_list
           (Qr.view ~words:ctx.lang.words ~label:ctx.lang.households.qr_code
              ~file:(id ^ ".svg") url)))
    (fun entry ->
      Editor.view ~words:ctx.lang.words ~csrf:ctx.csrf
        ~action:(Path.link Path.admin_link l.id)
        ~delete:(Delete.make ~id (Path.link Path.admin_link_delete l.id))
        entry
        (scope_inputs ctx.lang h ~except:l links ~scope:id entry))

let links sign_in focus (v : Core.Admin.Households.view)
    (ctx : Common.Context.t) =
  let h = v.profile.household in
  let free = Domain.Auth.unlinked h v.links in
  let entry =
    Option.value
      (Panel.editing New_link focus)
      ~default:
        (Entry.of_values
           (List.map
              (fun (u : Domain.User.t) ->
                (Wire.Auth.users, Wire.User.id_codec.encode u.id))
              free))
  in
  Card.view
    ([ h2 [ txt ctx.lang.households.sign_in_links ] ]
    @ List.map (link sign_in focus ctx h v.links) v.links
    @ (match v.links with
      | [] -> []
      | _ :: _ ->
          [
            Forms.button_form ~csrf:ctx.csrf
              ~action:(Path.link Path.admin_household_links_email h.id)
              ~a:[ a_class [ Forms.Class.quiet ] ]
              [ Icon.(view EmailOutline); txt ctx.lang.households.email_links ];
          ])
    @ [
        hr ();
        h3 [ txt ctx.lang.households.new_link ];
        (match free with
        | [] -> p [ txt ctx.lang.households.everyone_has_a_link ]
        | _ :: _ ->
            Editor.view ~words:ctx.lang.words
              ~submit:ctx.lang.households.create_link
              ~action:(Path.link Path.admin_household_links h.id)
              entry
              (scope_inputs ctx.lang h v.links ~scope:"new-link" entry)
              ~csrf:ctx.csrf);
      ])

let user focus (ctx : Common.Context.t) questions
    (((g : Domain.User.t), _) as person) =
  let switch path icon label =
    [
      Forms.button_form ~csrf:ctx.csrf ~action:(Path.link path g.id)
        ~a:[ a_class [ Forms.Class.quiet ] ]
        [ Icon.view icon; txt label ];
    ]
  in
  let reset =
    switch Path.admin_user_sign_in_reset KeyRemove
      ctx.lang.households.reset_sign_in
  in
  Part.User.card ctx questions person ~key:(User g.id) ~focus
    ~controls:
      (match (ctx.user, g.role) with
      | Some me, _ when me.id = g.id -> []
      | _, Admin ->
          switch Path.admin_user_demote ShieldOffOutline
            ctx.lang.households.remove_admin
          @ reset
      | _, Guest -> (
          switch Path.admin_user_promote ShieldAccountOutline
            ctx.lang.households.make_admin
          @ match g.sign_in with Link -> [] | Email | Passkey -> reset))
    ~delete:
      (Delete.make ~id:(Part.User.anchor g.id)
         (Path.link Path.admin_user_delete g.id))
    ~action:(Path.link Path.admin_user g.id)

let joining focus (h : Domain.Household.t) (ctx : Common.Context.t) =
  Card.view
    [
      h3 [ txt ctx.lang.households.add_to_household ];
      (let entry =
         Option.value
           (Panel.editing Joining focus)
           ~default:(Entry.of_values Wire.User.defaults)
       in
       Editor.view ~words:ctx.lang.words
         ~action:(Path.link Path.admin_household_users h.id)
         entry
         (Record.User.inputs ctx.lang ~scope:"joining" entry)
         ~csrf:ctx.csrf);
    ]

let view sign_in focus (v : Core.Admin.Households.view) (ctx : Common.Context.t)
    =
  let h = v.profile.household in
  Layout.admin ~title:(Record.Household.title h)
    ~crumbs:[ (ctx.lang.nav.guests, Path.link Path.admin_households ()) ]
    ctx
    ([
       household focus h ctx;
       invitations v ctx;
       links sign_in focus v ctx;
       h2 [ txt ctx.lang.nav.guests ];
     ]
    @ List.map (user focus ctx v.profile.questions) v.profile.users
    @ [ joining focus h ctx ])
