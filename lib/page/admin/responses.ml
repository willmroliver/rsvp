open Tyxml.Html
open Platform.Ui
module Selection = Wire.Selection
module Lists = Proof.Lists

let filtered e = Path.with_query (Selection.for_event e)

let status (l : Lang.t) =
  Option.fold ~none:l.responses.awaiting ~some:(function
    | Domain.Event.Accepted -> l.responses.coming
    | Declined -> l.responses.declined)

let event (l : Lang.t) (v : Core.Admin.Responses.overview)
    (event_users : Domain.Event.user Lists.non_empty) =
  let e = event_users.head.event in
  let users = Lists.to_list event_users in
  Card.view
    [
      Stack.view ~dir:Row ~spread:true
        [
          h2
            [
              Forms.link
                (filtered e.id (Path.link Path.admin_responses ()))
                [ txt (Domain.Text.local l.language e.title) ];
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
           (Domain.Event.tally users));
      Table.view ~empty:l.responses.nobody_invited_yet
        ~headers:[ l.table.guest; l.responses.status ]
        ~row:(fun ((h : Domain.Household.t), (r : Domain.Event.user)) ->
          [
            [
              Forms.link
                (Path.link Path.admin_household h.id)
                [ txt (Domain.User.full_name r.user) ];
            ];
            [ txt (status l r.response) ];
          ])
        (Domain.Household.pair v.households
           (fun (r : Domain.Event.user) -> r.user.id)
           users);
    ]

let view ((v : Core.Admin.Responses.overview), filter) (ctx : Common.Context.t)
    =
  Layout.admin ~title:ctx.lang.nav.responses
    ~actions:
      (Option.fold ~none:[]
         ~some:(fun _ ->
           [
             Forms.button_link
               (Path.link Path.admin_responses ())
               [
                 Icon.(view FilterRemoveOutline);
                 txt ctx.lang.responses.show_all_events;
               ];
           ])
         filter)
    ctx
    (match v.by_event with
    | [] -> [ p [ txt ctx.lang.events.no_events_yet ] ]
    | events -> List.map (event ctx.lang v) events)
