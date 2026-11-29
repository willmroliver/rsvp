open Tyxml.Html
open Platform.Ui
module D = Domain
module Selection = Wire.Selection
module Lists = Platform.Proof.Lists

let filtered e = Path.with_query (Selection.for_event e)

let status =
  Option.fold ~none:"Awaiting" ~some:(function
    | D.Event.Accepted -> "Coming"
    | Declined -> "Declined")

let event (s : Core.Admin.overview) (rows : D.Event.user Lists.non_empty) =
  let e = rows.head.event in
  let users = Lists.to_list rows in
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
           (fun (a, n) -> (status a, string_of_int n))
           (D.Event.tally users));
      Table.view ~empty:"Nobody invited yet" ~headers:[ "Guest"; "Status" ]
        ~row:(fun ((h : D.Household.t), (r : D.Event.user)) ->
          [
            [
              Forms.link
                (Path.link Path.admin_household h.id)
                [ txt (D.User.full_name r.user) ];
            ];
            [ txt (status r.response) ];
          ])
        (D.Household.within s.households
           (fun (r : D.Event.user) -> r.user.id)
           users);
    ]

let view ((s : Core.Admin.overview), filter) ctx =
  let shown =
    Option.fold ~none:s.events
      ~some:(fun id ->
        List.filter
          (fun (rows : D.Event.user Lists.non_empty) -> rows.head.event.id = id)
          s.events)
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
