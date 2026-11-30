open Tyxml.Html
open Platform.Ui
module D = Domain

let style = Css.event

let view (l : Lang.t) maps (e : D.Event.id D.Event.t) =
  let venue = D.Text.to_string e.venue in
  let address = Record.Address.lines e.address in
  let location = Record.Event.location e in
  let offsite icon text url =
    a
      ~a:
        [
          a_href (Uri.to_string url);
          a_target "_blank";
          a_class [ "button"; "quiet" ];
        ]
      [ Icon.view icon; txt text ]
  in
  let directions =
    [
      offsite Icon.Apple l.event.apple_maps
        (Uri.with_query'
           (Uri.of_string "https://maps.apple.com/")
           [ ("q", venue); ("address", address) ]);
      offsite Icon.GoogleMaps l.event.google_maps
        (Uri.with_query'
           (Uri.of_string "https://www.google.com/maps/search/")
           [ ("api", "1"); ("query", location) ]);
    ]
  in
  [
    h2 [ txt (D.Text.to_string (D.Localised.get l.language e.title)) ];
    Stack.view ~gap:Small
      [
        p [ txt (Record.Event.schedule l e.schedule) ];
        p [ txt venue ];
        p [ small [ txt address ] ];
      ];
  ]
  @ Option.fold ~none:[]
      ~some:(fun d ->
        [ p [ txt (D.Text.to_string (D.Localised.get l.language d)) ] ])
      e.description
  @ [
      div
        ~a:[ Css.cls style ]
        ([
           Forms.link
             ~a:[ a_class [ "button"; "quiet" ] ]
             (Path.link Path.event_calendar e.id)
             [ Icon.(view CalendarPlusOutline); txt l.event.calendar ];
           offsite Icon.Google l.event.google_calendar
             (Calendar.google l Calendar.london e);
         ]
        @
        match maps with
        | None -> directions
        | Some key ->
            [
              details
                (summary [ Icon.(view MapOutline); txt l.event.map ])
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
                      Stack.view ~dir:Row ~gap:Small directions;
                    ];
                ];
            ]);
    ]
