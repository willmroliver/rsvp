open Tyxml.Html
open Html
open Component
module D = Domain
module Selection = Wire.Answers

let filtered e = Path.with_query (Selection.for_event e)

let status = function
  | Some D.Rsvp.Coming -> "Coming"
  | Some NotComing -> "Declined"
  | None -> "Awaiting"

let statuses = [ Some D.Rsvp.Coming; Some NotComing; None ]

let event (s : Core.Admin.overview) (e : D.Event.id D.Event.event) =
  let attendees = Core.Admin.attendees s e.id in
  Card.view
    [
      Stack.view ~dir:Row ~spread:true
        [
          h2
            [
              Forms.link
                (filtered e.id (Path.link Path.admin_responses ()))
                [ txt (D.Text.to_string e.title) ];
            ];
          Forms.button_link
            (Path.with_query
               (Selection.encode
                  { scope = Event e.id; question = None; option = None })
               (Path.link Path.admin_answers ()))
            [ txt "Answers"; Icon.(view ArrowRight) ];
        ];
      p [ small [ txt (Record.Event.schedule e.schedule) ] ];
      Details.view
        (List.map
           (fun st ->
             ( status st,
               string_of_int
                 (List.length
                    (List.filter
                       (fun (a : Core.Admin.attendee) -> a.status = st)
                       attendees)) ))
           statuses);
      Table.view ~empty:"Nobody invited yet" ~headers:[ "Guest"; "Status" ]
        ~row:(fun (a : Core.Admin.attendee) ->
          [
            [
              Forms.link
                (Path.link Path.admin_household a.household.id)
                [ txt (D.Guest.full_name a.guest) ];
            ];
            [ txt (status a.status) ];
          ])
        attendees;
    ]

let view ((s : Core.Admin.overview), filter) ctx =
  let shown =
    Option.fold ~none:s.events
      ~some:(fun id ->
        List.filter (fun (e : _ D.Event.event) -> e.id = id) s.events)
      filter
  in
  Layout.admin ~title:"Responses"
    ~actions:
      (Option.fold ~none:[]
         ~some:(fun _ ->
           [
             Forms.button_link
               (Path.link Path.admin_responses ())
               [ txt "Show all events" ];
           ])
         filter)
    ctx
    (match shown with
    | [] -> [ p [ txt "No events yet." ] ]
    | events -> List.map (event s) events)
