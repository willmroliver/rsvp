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

let tagging entry (l : Lang.t) tags =
  div
    ~a:[ Css.cls Css.households_invitation ]
    [
      Widget.render ~words:l.words ~name:Wire.Household.tag
        ~label:l.households.tag
        ~encode:(fun id -> [ Wire.Tag.id_codec.encode id ])
        (Segments
           (List.map
              (fun (t : _ Domain.Tag.t) -> (t.id, Domain.Text.to_string t.name))
              tags))
        entry;
      Stack.view ~dir:Row ~gap:Small
        [
          button
            ~a:
              [
                a_button_type `Submit;
                a_formaction
                  (Path.to_string (Path.link Path.admin_user_tags ()));
                a_class [ Forms.Class.quiet ];
              ]
            [ Icon.(view TagOutline); txt l.households.add_tag ];
          button
            ~a:
              [
                a_button_type `Submit;
                a_formaction
                  (Path.to_string (Path.link Path.admin_user_tags_delete ()));
                a_class [ Forms.Class.quiet ];
              ]
            [ Icon.(view Close); txt l.households.remove_tag ];
        ];
    ]

let invitation entry (l : Lang.t) events =
  div
    ~a:[ Css.cls Css.households_invitation ]
    ([
       Widget.render ~words:l.words ~name:Wire.Household.event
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
    @ Field.error Wire.Household.selected
        (Option.map
           (Widget.message l.words (Checks []))
           (Entry.reason entry Wire.Household.selected)))

let list_link filter =
  Path.with_query
    (Wire.Household.filter_query filter)
    (Path.link Path.admin_households ())

let filters (v : Core.Admin.Households.listing) (l : Lang.t) =
  let toggle text values set value =
    let others = List.filter (( <> ) value) values in
    ( text,
      list_link
        (set (if List.mem value values then others else others @ [ value ])),
      List.mem value values )
  in
  let current = v.filter in
  [
    Tabs.view ~label:l.households.everyone
      [
        ( l.households.everyone,
          list_link Domain.Household.everyone,
          current = Domain.Household.everyone );
      ];
  ]
  @ (match v.tags with
    | [] -> []
    | tags ->
        [
          strong [ txt l.households.tagged ];
          Tabs.view ~label:l.households.tagged
            (List.map
               (fun (t : _ Domain.Tag.t) ->
                 toggle
                   (Domain.Text.to_string t.name)
                   current.tagged
                   (fun tagged -> { current with tagged })
                   t.id)
               tags);
        ])
  @ List.concat_map
      (fun (e : _ Domain.Event.t) ->
        let title = Domain.Text.local l.language e.title in
        [
          strong [ txt title ];
          Tabs.view ~label:title
            [
              toggle l.households.invited current.invited
                (fun invited -> { current with invited })
                e.id;
              toggle l.households.not_invited current.uninvited
                (fun uninvited -> { current with uninvited })
                e.id;
            ];
        ])
      v.events

let tag (l : Lang.t) ((t : _ Domain.Tag.t), group) =
  let name = Domain.Text.to_string t.name in
  Forms.link
    ~a:[ Css.cls Css.households_tag ]
    (list_link { Domain.Household.everyone with tagged = [ t.id ] })
    [
      txt
        (match group with
        | Domain.User.Everyone -> name
        | Only users ->
            l.households.tag_and_names ~tag:name
              ~names:(Record.Household.names users));
    ]

let list entry (v : Core.Admin.Households.listing) (ctx : Common.Context.t) =
  let l = ctx.lang in
  let page = v.households in
  let selected = Entry.values entry Wire.Household.selected in
  let select extent icon label =
    button
      ~a:
        [
          a_button_type `Submit;
          a_formaction
            (Path.to_string (Path.link Path.admin_households_select ()));
          a_name Wire.Household.select;
          a_text_value (Wire.Household.select_codec.encode extent);
          a_class [ Forms.Class.quiet ];
        ]
      [ Icon.view icon; txt label ]
  in
  let checkbox (h : Domain.Household.t) =
    let value = Wire.Household.id_codec.encode h.id in
    input
      ~a:
        ([
           a_input_type `Checkbox;
           a_name Wire.Household.selected;
           a_value value;
           a_aria "label"
             [ l.households.select ~name:(Record.Household.title h) ];
         ]
        @ if List.mem value selected then [ a_checked () ] else [])
      ()
  in
  let tag_column =
    match v.tags with
    | [] -> None
    | _ :: _ ->
        Some
          (fun (r : Core.Admin.Households.item) ->
            [ div (List.map (tag l) r.tagged) ])
  in
  let table select =
    Table.view ~empty:l.households.no_guests_yet
      ~headers:
        (Option.fold ~none:[] ~some:(Fun.const [ "" ]) select
        @ [ l.households.household; l.nav.guests ]
        @ Option.fold ~none:[]
            ~some:(Fun.const [ l.households.tags ])
            tag_column
        @ List.map
            (fun (e : _ Domain.Event.t) -> Domain.Text.local l.language e.title)
            v.events)
      ~row:(fun (r : Core.Admin.Households.item) ->
        let h = r.household in
        Option.fold ~none:[] ~some:(fun select -> [ [ select h ] ]) select
        @ [
            [
              Forms.link
                (Path.with_query
                   (Wire.Household.filter_query v.filter)
                   (Path.link Path.admin_household h.id))
                [ txt (Record.Household.title h) ];
            ];
            [ txt (Record.Household.names h.users) ];
          ]
        @ Option.fold ~none:[] ~some:(fun cell -> [ cell r ]) tag_column
        @ List.map (fun (_, invited) -> tally l invited) r.invitations)
      page.items
  in
  let bars =
    (match v.events with [] -> [] | events -> [ invitation entry l events ])
    @ match v.tags with [] -> [] | tags -> [ tagging entry l tags ]
  in
  Layout.admin ~title:l.nav.guests
    ~actions:
      [
        Forms.button_link ~classes:[ Forms.Class.quiet ]
          (Path.link Path.admin_tags ())
          [ Icon.(view TagOutline); txt l.nav.tags ];
        Forms.button_link
          (Path.link Path.admin_household_new ())
          [ Icon.(view Plus); txt l.households.add_guest ];
      ]
    ctx
    ((match (v.events, v.tags) with
       | [], [] -> []
       | _ -> [ Card.view (filters v l) ])
    @ [
        (match bars with
        | [] -> table None
        | bars ->
            Forms.post ~csrf:ctx.csrf
              ~action:
                (match v.events with
                | [] -> Path.link Path.admin_user_tags ()
                | _ :: _ -> Path.link Path.admin_invitations ())
              (Entry.problems l.words entry
              @ List.map Forms.hidden
                  (Wire.Household.encode_query
                     {
                       args = page.args;
                       filter = v.filter;
                       selected = [];
                       event = None;
                       tag = None;
                     })
              @ bars
              @ [
                  Stack.view ~dir:Row ~gap:Small
                    [
                      select `All CheckboxMultipleMarkedOutline
                        l.households.select_all;
                      select `None CheckboxMultipleBlankOutline
                        l.households.select_none;
                    ];
                  table (Some checkbox);
                ]));
        Pager.view ~words:l.words
          ~keep:(Wire.Household.filter_query v.filter)
          (Path.link Path.admin_households ())
          page;
      ])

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
      (match v.invitations with
      | [] ->
          p
            [
              txt (ctx.lang.households.no_events_yet ^ " ");
              Forms.link
                (Path.link Path.admin_events ())
                [ txt ctx.lang.nav.events ];
              txt ".";
            ]
      | _ :: _ ->
          let h = v.profile.household in
          let l = ctx.lang in
          Table.view ~empty:l.events.no_events_yet
            ~headers:[ l.households.event; l.responses.status; "" ]
            ~row:(fun ((e : _ Domain.Event.t), invited) ->
              let fields =
                [
                  (Wire.Household.selected, Wire.Household.id_codec.encode h.id);
                  (Wire.Household.event, Wire.Event.id_codec.encode e.id);
                  ( Encoding.Field.back,
                    Path.to_string (Path.link Path.admin_household h.id) );
                ]
              in
              [
                [ txt (Domain.Text.local l.language e.title) ];
                (match invited with
                | [] -> [ txt l.households.not_invited ]
                | invited -> tally l invited);
                [
                  (match invited with
                  | [] ->
                      Stack.view ~dir:Row ~end_:true
                        [
                          Forms.button_form ~csrf:ctx.csrf ~fields
                            ~action:(Path.link Path.admin_invitations ())
                            ~a:[ a_class [ Forms.Class.quiet ] ]
                            [ Icon.(view Plus); txt l.households.invite ];
                        ]
                  | _ :: _ ->
                      Delete.confirm ~impact:l.households.uninvite_drops_replies
                        ~id:("uninvite-" ^ Wire.Event.id_codec.encode e.id)
                        (Forms.button_form ~csrf:ctx.csrf ~fields
                           ~action:(Path.link Path.admin_invitations_delete ())
                           ~a:[ a_class [ Forms.Class.danger ] ]
                           [
                             Icon.(view TrashCanOutline);
                             txt l.households.uninvite;
                           ]));
                ];
              ])
            v.invitations);
    ]

let link_inputs (lang : Lang.t) h ?except links ~scope entry =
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
        (link_inputs ctx.lang h ~except:l links ~scope:id entry))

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
              (link_inputs ctx.lang h v.links ~scope:"new-link" entry)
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

let tags (v : Core.Admin.Households.view) (ctx : Common.Context.t) =
  let l = ctx.lang in
  Card.view
    [
      h2 [ txt l.households.tags ];
      (match v.tags with
      | [] ->
          p
            [
              txt (l.households.no_tags_yet ^ " ");
              Forms.link (Path.link Path.admin_tags ()) [ txt l.nav.tags ];
              txt ".";
            ]
      | tags ->
          let entry = Entry.of_values (Wire.Tag.encode_user_tags v.tagged) in
          Forms.form ~csrf:ctx.csrf
            ~action:(Path.link Path.admin_household_tags v.profile.household.id)
            ~submit:[ txt l.households.save_tags ]
            (List.map
               (fun (u : Domain.User.t) ->
                 let name = Wire.Tag.user_tags_name u.id in
                 Choices.view ~look:Switches ~kind:`Checkbox ~name ~id:name
                   ~legend:(Domain.User.full_name u)
                   ~selected:(Entry.values entry name)
                   (List.map
                      (fun (t : _ Domain.Tag.t) ->
                        ( Wire.Tag.id_codec.encode t.id,
                          Domain.Text.to_string t.name ))
                      tags))
               (Proof.Lists.to_list v.profile.household.users)));
    ]

let view sign_in ?(filter = Domain.Household.everyone) focus
    (v : Core.Admin.Households.view) (ctx : Common.Context.t) =
  let h = v.profile.household in
  Layout.admin ~title:(Record.Household.title h)
    ~crumbs:[ (ctx.lang.nav.guests, list_link filter) ]
    ctx
    ([
       household focus h ctx;
       invitations v ctx;
       tags v ctx;
       links sign_in focus v ctx;
       h2 [ txt ctx.lang.nav.guests ];
     ]
    @ List.map (user focus ctx v.profile.questions) v.profile.users
    @ [ joining focus h ctx ])
