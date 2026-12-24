open Tyxml.Html
open Platform.Ui

type key = Editing | Adding
type focus = key Panel.focus

let list events (ctx : Common.Context.t) =
  Layout.admin ~title:ctx.lang.nav.events
    ~actions:
      [
        Forms.button_link
          (Path.link Path.admin_event_new ())
          [ Icon.(view Plus); txt ctx.lang.events.add_event ];
      ]
    ctx
    [
      Table.view ~empty:ctx.lang.events.no_events_yet
        ~headers:
          [
            ctx.lang.events.event; ctx.lang.event.schedule; ctx.lang.event.venue;
          ]
        ~row:(fun (e : Domain.Event.(id t)) ->
          [
            [
              Forms.link
                (Path.link Path.admin_event e.id)
                [ txt (Domain.Text.local ctx.lang.language e.title) ];
            ];
            [ txt (Record.Event.schedule ctx.lang e.schedule) ];
            [ txt (Domain.Text.to_string e.venue) ];
          ])
        events;
    ]

let create state (ctx : Common.Context.t) =
  Layout.admin ~title:ctx.lang.events.add_event
    ~crumbs:[ (ctx.lang.nav.events, Path.link Path.admin_events ()) ]
    ctx
    [
      Card.view
        [
          Editor.view ~words:ctx.lang.words
            ~action:(Path.link Path.admin_events ())
            state
            (Record.Event.inputs ctx.lang state
            @ Record.Address.inputs ctx.lang state)
            ~csrf:ctx.csrf;
        ];
    ]

let form (l : Lang.t) (f : _ Domain.Form.t) =
  Stack.view ~dir:Row ~spread:true
    [
      Forms.link
        (Path.link Path.admin_form f.id)
        [ txt (Domain.Text.local l.language f.title) ];
      small [ txt (Record.Form.questions l f.questions) ];
    ]

let add (ctx : Common.Context.t) event entry =
  Editor.view ~words:ctx.lang.words ~submit:ctx.lang.events.add_form
    ~action:(Path.link Path.admin_event_forms event)
    entry
    (Record.Form.inputs ctx.lang ~scope:"add" entry)
    ~csrf:ctx.csrf

let view focus (e : Domain.Event.(id t)) (ctx : Common.Context.t) =
  Layout.admin
    ~title:(Domain.Text.local ctx.lang.language e.title)
    ~crumbs:[ (ctx.lang.nav.events, Path.link Path.admin_events ()) ]
    ~actions:
      [
        Forms.button_link
          (Path.with_query
             (Wire.Selection.for_event e.id)
             (Path.link Path.admin_responses ()))
          [ Icon.(view AccountCheckOutline); txt ctx.lang.nav.responses ];
        Forms.button_link
          (Path.with_query
             (Wire.Selection.for_event e.id)
             (Path.link Path.admin_answers ()))
          [ Icon.(view ClipboardTextOutline); txt ctx.lang.forms.answers ];
        Delete.standalone ~label:ctx.lang.events.delete_event
          (Delete.make ~id:"event" (Path.link Path.admin_event_delete e.id))
          ~csrf:ctx.csrf;
      ]
    ctx
    [
      Card.view
        [
          Editable.view ~id:"event"
            ~editing:(Panel.editing Editing focus)
            ~values:(Wire.Event.encode ctx.lang.language e)
            (Details.view
               (Record.Event.display ctx.lang (ctx.lang.language, e)
               @ [ Record.Address.summary ctx.lang (Some e.address) ]))
            (fun entry ->
              Editor.view ~words:ctx.lang.words ~csrf:ctx.csrf
                ~action:(Path.link Path.admin_event e.id)
                entry
                (Record.Event.inputs ctx.lang ~scope:"event" entry
                @ Record.Address.inputs ctx.lang ~scope:"event" entry));
        ];
      Card.view
        ([ h2 [ txt ctx.lang.nav.forms ] ]
        @ (match e.forms with
          | [] -> [ p [ txt ctx.lang.events.no_forms_yet ] ]
          | fs -> List.map (form ctx.lang) fs)
        @ [
            hr ();
            h3 [ txt ctx.lang.events.add_form ];
            add ctx e.id (Panel.entry Adding focus);
          ]);
    ]
