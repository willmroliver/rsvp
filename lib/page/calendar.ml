module D = Domain
module Icalendar = Platform.Encoding.Icalendar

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
       "SUMMARY:" ^ Icalendar.escape (D.Text.local l.language e.title);
       "LOCATION:" ^ Icalendar.escape (Record.Event.location e);
       "URL:" ^ Uri.to_string origin;
     ]
    @ Option.fold ~none:[]
        ~some:(fun d ->
          [ "DESCRIPTION:" ^ Icalendar.escape (D.Text.local l.language d) ])
        e.description)

let file l zone ~origin ~now events =
  block "VCALENDAR"
    ([
       "VERSION:2.0";
       "PRODID:-//rsvp//EN";
       "CALSCALE:GREGORIAN";
       "METHOD:PUBLISH";
       "X-WR-CALNAME:" ^ Icalendar.escape Common.Site.title;
       "REFRESH-INTERVAL;VALUE=DURATION:PT6H";
       "X-PUBLISHED-TTL:PT6H";
     ]
    @ block "VTIMEZONE" (("TZID:" ^ zone.name) :: zone.rules)
    @ List.concat_map (event l zone ~origin ~stamp:(utc now)) events)
  |> Icalendar.fold

let google (l : Lang.t) zone (e : _ D.Event.t) =
  Uri.with_query'
    (Uri.of_string "https://calendar.google.com/calendar/render")
    ([
       ("action", "TEMPLATE");
       ("text", D.Text.local l.language e.title);
       ("dates", local e.schedule.from ^ "/" ^ local e.schedule.until);
       ("ctz", zone.name);
       ("location", Record.Event.location e);
     ]
    @ Option.fold ~none:[]
        ~some:(fun d -> [ ("details", D.Text.local l.language d) ])
        e.description)
