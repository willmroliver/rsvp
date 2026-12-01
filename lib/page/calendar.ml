module D = Domain

type zone = { name : string; rules : string list }

let block name lines = (("BEGIN:" ^ name) :: lines) @ [ "END:" ^ name ]

let london =
  {
    name = "Europe/London";
    rules =
      block "DAYLIGHT"
        [
          "TZOFFSETFROM:+0000";
          "TZOFFSETTO:+0100";
          "TZNAME:BST";
          "DTSTART:19700329T010000";
          "RRULE:FREQ=YEARLY;BYMONTH=3;BYDAY=-1SU";
        ]
      @ block "STANDARD"
          [
            "TZOFFSETFROM:+0100";
            "TZOFFSETTO:+0000";
            "TZNAME:GMT";
            "DTSTART:19701025T020000";
            "RRULE:FREQ=YEARLY;BYMONTH=10;BYDAY=-1SU";
          ];
  }

let media = "text/calendar"

let escape s =
  String.concat ""
    (List.map
       (function
         | ('\\' | ';' | ',') as c -> "\\" ^ String.make 1 c
         | '\n' -> "\\n"
         | '\r' -> ""
         | c -> String.make 1 c)
       (List.of_seq (String.to_seq s)))

let rec fold limit line =
  let rec cut i =
    let next = i + Uchar.utf_decode_length (String.get_utf_8_uchar line i) in
    if next > limit then i else cut next
  in
  if String.length line <= limit then [ line ]
  else
    let i = cut 0 in
    String.sub line 0 i :: fold 74 (String.sub line i (String.length line - i))

let local ({ date; time } : D.Calendar.datetime) =
  Printf.sprintf "%04d%02d%02dT%02d%02d00"
    (D.Calendar.Year.to_int date.year)
    (D.Calendar.Month.to_int date.month)
    (date.day :> int)
    (D.Calendar.Hour.to_int time.hour)
    (D.Calendar.Minute.to_int time.minute)

let utc now =
  let t = Unix.gmtime now in
  Printf.sprintf "%04d%02d%02dT%02d%02d%02dZ" (t.tm_year + 1900) (t.tm_mon + 1)
    t.tm_mday t.tm_hour t.tm_min t.tm_sec

let event (l : Lang.t) zone ~origin ~stamp (e : D.Event.id D.Event.t) =
  let at name dt = Printf.sprintf "%s;TZID=%s:%s" name zone.name (local dt) in
  block "VEVENT"
    ([
       Printf.sprintf "UID:%d@%s" (D.Event.id_to_int e.id)
         (Uri.host_with_default origin);
       "DTSTAMP:" ^ stamp;
       at "DTSTART" e.schedule.from;
       at "DTEND" e.schedule.until;
       "SUMMARY:" ^ escape (D.Text.show l.language e.title);
       "LOCATION:" ^ escape (Record.Event.location e);
       "URL:" ^ Uri.to_string origin;
     ]
    @ Option.fold ~none:[]
        ~some:(fun d -> [ "DESCRIPTION:" ^ escape (D.Text.show l.language d) ])
        e.description)

let file l zone ~origin ~now events =
  block "VCALENDAR"
    ([
       "VERSION:2.0";
       "PRODID:-//rsvp//EN";
       "CALSCALE:GREGORIAN";
       "METHOD:PUBLISH";
       "X-WR-CALNAME:" ^ escape Common.Site.title;
       "REFRESH-INTERVAL;VALUE=DURATION:PT6H";
       "X-PUBLISHED-TTL:PT6H";
     ]
    @ block "VTIMEZONE" (("TZID:" ^ zone.name) :: zone.rules)
    @ List.concat_map (event l zone ~origin ~stamp:(utc now)) events)
  |> List.map (fun line -> String.concat "\r\n " (fold 75 line) ^ "\r\n")
  |> String.concat ""

let google (l : Lang.t) zone (e : _ D.Event.t) =
  Uri.with_query'
    (Uri.of_string "https://calendar.google.com/calendar/render")
    ([
       ("action", "TEMPLATE");
       ("text", D.Text.show l.language e.title);
       ("dates", local e.schedule.from ^ "/" ^ local e.schedule.until);
       ("ctz", zone.name);
       ("location", Record.Event.location e);
     ]
    @ Option.fold ~none:[]
        ~some:(fun d -> [ ("details", D.Text.show l.language d) ])
        e.description)
