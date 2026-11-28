open Tyxml.Html
open Platform.Ui
module D = Domain
module Entry = Platform.Ui.Entry

type key = Editing | Adding
type focus = key Platform.Ui.Panel.focus

let event =
  Platform.Ui.Section.(
    Record.Event.section
    ++ map (fun (e : _ D.Event.event) -> e.address) Record.Address.section)

let list events ctx =
  Layout.admin ~title:"Events"
    ~actions:
      [
        Forms.button_link
          (Path.link Path.admin_event_new ())
          [ Icon.(view Plus); txt "Add event" ];
      ]
    ctx
    [
      Table.view ~empty:"No events yet"
        ~headers:[ "Event"; "When"; "Venue" ]
        ~row:(fun (e : D.Event.id D.Event.event) ->
          [
            [
              Forms.link
                (Path.link Path.admin_event e.id)
                [ txt (D.Text.to_string e.title) ];
            ];
            [ txt (Record.Event.schedule e.schedule) ];
            [ txt (D.Text.to_string e.venue) ];
          ])
        events;
    ]

let create state ctx =
  Layout.admin ~title:"Add event" ctx
    [
      Card.view
        [
          Platform.Ui.Editor.view
            ~action:(Path.link Path.admin_events ())
            state
            (Record.Event.inputs state @ Record.Address.inputs state)
            ~csrf:ctx.csrf;
        ];
    ]

let form (f : _ D.Form.form) =
  Stack.view ~dir:Row ~spread:true
    [
      Forms.link
        (Path.link Path.admin_form f.id)
        [ txt (D.Text.to_string f.title) ];
      small [ txt (Record.Form.questions f.questions) ];
    ]

let add (ctx : Common.Context.t) event entry =
  Platform.Ui.Editor.view ~submit:"Add form"
    ~action:(Path.link Path.admin_event_forms event)
    entry
    (Record.Form.inputs ~scope:"add" entry)
    ~csrf:ctx.csrf

let view focus ((e : D.Event.id D.Event.event), forms) (ctx : Common.Context.t)
    =
  Layout.admin ~title:(D.Text.to_string e.title)
    ~actions:
      [
        Forms.button_link
          (Path.with_query
             (Wire.Answers.for_event e.id)
             (Path.link Path.admin_responses ()))
          [ txt "Responses" ];
        Forms.button_link
          (Path.with_query
             (Wire.Answers.for_event e.id)
             (Path.link Path.admin_answers ()))
          [ txt "Answers" ];
        Platform.Ui.Delete.standalone ~label:"Delete event"
          (Platform.Ui.Delete.make ~id:"event"
             (Path.link Path.admin_event_delete e.id))
          ~csrf:ctx.csrf;
      ]
    ctx
    [
      Card.view
        [
          Platform.Ui.Panel.view ~id:"event"
            ~action:(Path.link Path.admin_event e.id)
            ~key:Editing ~focus event e ~csrf:ctx.csrf;
        ];
      Card.view
        ([ h2 [ txt "Forms" ] ]
        @ (match forms with
          | [] -> [ p [ txt "No forms yet. Add one to ask guests questions." ] ]
          | fs -> List.map form fs)
        @ [
            hr ();
            h3 [ txt "Add a form" ];
            add ctx e.id (Platform.Ui.Panel.entry Adding focus);
          ]);
    ]
