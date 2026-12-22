open Tyxml.Html
open Platform.Ui
module D = Domain

let style = Css.event

let offsite ?(a = []) url content =
  Tyxml.Html.a
    ~a:
      ([
         a_href (Uri.to_string url);
         a_target "_blank";
         a_class [ Forms.Class.button; Forms.Class.quiet ];
       ]
      @ a)
    content

let view (l : Lang.t) maps (e : D.Event.id D.Event.t) =
  let venue = D.Text.to_string e.venue in
  let address = Record.Address.lines e.address in
  let location = Record.Event.location e in
  let apple =
    offsite
      (Uri.with_query'
         (Uri.of_string "https://maps.apple.com/")
         [ ("q", venue); ("address", address) ])
      [ Icon.(view Apple); txt l.event.apple_maps ]
  in
  [
    h2 [ txt (D.Text.local l.language e.title) ];
    Stack.view ~gap:Small
      [
        p [ txt (Record.Event.schedule l e.schedule) ];
        p [ txt venue ];
        p [ small [ txt address ] ];
      ];
  ]
  @ Option.fold ~none:[]
      ~some:(fun d -> [ p [ txt (D.Text.local l.language d) ] ])
      e.description
  @ [
      div
        ~a:[ Css.cls style ]
        (match maps with
        | None ->
            [
              apple;
              offsite
                (Uri.with_query'
                   (Uri.of_string "https://www.google.com/maps/search/")
                   [ ("api", "1"); ("query", location) ])
                [ Icon.(view GoogleMaps); txt l.event.google_maps ];
            ]
        | Some key ->
            [
              details
                (summary [ Icon.(view MapOutline); txt l.event.show_map ])
                [
                  Stack.view ~gap:Small
                    [
                      iframe
                        ~a:
                          [
                            a_src
                              (Uri.to_string
                                 (Uri.with_query'
                                    (Uri.of_string
                                       "https://www.google.com/maps/embed/v1/place")
                                    [ ("key", key); ("q", location) ]));
                            a_loading `Lazy;
                            a_title location;
                          ]
                        [];
                      apple;
                    ];
                ];
            ]);
    ]

let calendar (l : Lang.t) (e : D.Event.id D.Event.t) =
  div
    ~a:[ Css.cls Css.event_calendar ]
    [
      Forms.link
        ~a:[ a_class [ Forms.Class.button; Forms.Class.quiet ] ]
        (Path.link Path.event_calendar e.id)
        [ Icon.(view CalendarPlusOutline); txt l.event.add_to_calendar ];
      offsite
        ~a:
          [
            a_aria "label" [ l.event.add_to_google_calendar ];
            a_title l.event.add_to_google_calendar;
          ]
        (Calendar.google l Calendar.london e)
        [ Icon.(view Google) ];
    ]
