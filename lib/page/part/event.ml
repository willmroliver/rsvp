open Tyxml.Html
module D = Domain

let style = Css.event

let view (l : Lang.t) maps (e : _ D.Event.t) =
  let venue = D.Text.to_string e.venue in
  let address = Record.Address.lines e.address in
  let location = Record.Event.location e in
  [
    h2 [ txt (D.Text.to_string (D.Localised.get l.language e.title)) ];
    Platform.Ui.Stack.view ~gap:Small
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
        (List.map
           (fun (text, url) -> a ~a:[ a_href (Uri.to_string url) ] [ txt text ])
           [
             ( l.event.apple_maps,
               Uri.with_query'
                 (Uri.of_string "https://maps.apple.com/")
                 [ ("q", venue); ("address", address) ] );
             ( l.event.google_maps,
               Uri.with_query'
                 (Uri.of_string "https://www.google.com/maps/search/")
                 [ ("api", "1"); ("query", location) ] );
             (l.event.google_calendar, Calendar.google l Calendar.london e);
           ]
        @ Option.fold ~none:[]
            ~some:(fun key ->
              [
                details
                  (summary [ txt l.event.map ])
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
                  ];
              ])
            maps);
    ]
