open Tyxml.Html
open Html
open Component
module D = Domain
module Entry = Common.Entry

let event : D.Event.id D.Event.event Common.Section.t =
  Common.Section.(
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
          Part.Editor.view
            ~action:(Path.link Path.admin_events ())
            state
            (Record.Event.inputs state @ Record.Address.inputs state)
            ctx;
        ];
    ]

let forms = function
  | [] -> [ p [ txt "No forms yet. Add one to ask guests questions." ] ]
  | fs ->
      List.map
        (fun (f : _ D.Form.form) ->
          Stack.view ~dir:Row ~spread:true
            [
              Forms.link
                (Path.link Path.admin_form f.id)
                [ txt (D.Text.to_string f.title) ];
              small [ txt (Record.Form.questions f.questions) ];
            ])
        fs
