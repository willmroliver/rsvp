open Tyxml.Html
open Platform.Ui
module D = Domain
module Selection = Wire.Selection
module Lists = Platform.Proof.Lists

let filtered e = Path.with_query (Selection.for_event e)

let status (l : Lang.t) =
  Option.fold ~none:l.responses.waiting ~some:(function
    | D.Event.Accepted -> l.responses.coming
    | Declined -> l.responses.declined)

let event (l : Lang.t) (s : Core.Admin.overview)
    (rows : D.Event.user Lists.non_empty) =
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
                [ txt (D.Text.to_string (D.Localised.get l.language e.title)) ];
            ];
          Forms.button_link
            (Path.with_query
               (Selection.encode
                  { scope = Event e.id; question = None; option = None })
               (Path.link Path.admin_answers ()))
            [ txt l.forms.answers; Icon.(view ArrowRight) ];
        ];
      p [ small [ txt (Record.Event.schedule l e.schedule) ] ];
      Details.view
        (List.map
           (fun (a, n) -> (status l a, string_of_int n))
           (D.Event.tally users));
      Table.view ~empty:l.responses.empty
        ~headers:[ l.table.guest; l.responses.status ]
        ~row:(fun ((h : D.Household.t), (r : D.Event.user)) ->
          [
            [
              Forms.link
                (Path.link Path.admin_household h.id)
                [ txt (D.User.full_name r.user) ];
            ];
            [ txt (status l r.response) ];
          ])
        (D.Household.within s.households
           (fun (r : D.Event.user) -> r.user.id)
           users);
    ]

let view ((s : Core.Admin.overview), filter) (ctx : Common.Context.t) =
  let shown =
    Option.fold ~none:s.events
      ~some:(fun id ->
        List.filter
          (fun (rows : D.Event.user Lists.non_empty) -> rows.head.event.id = id)
          s.events)
      filter
  in
  Layout.admin ~title:ctx.lang.nav.responses
    ~actions:
      (Option.fold ~none:[]
         ~some:(fun _ ->
           [
             Forms.button_link
               (Path.link Path.admin_responses ())
               [ txt ctx.lang.responses.all ];
           ])
         filter)
    ctx
    (match shown with
    | [] -> [ p [ txt ctx.lang.events.empty ] ]
    | events -> List.map (event ctx.lang s) events)
