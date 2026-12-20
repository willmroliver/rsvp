open Harness
open Rsvp.Domain.Calendar
module G = QCheck2.Gen
module W = Rsvp.Wire.Calendar

let ints { date; time } =
  ( Year.to_int date.year,
    Month.to_int date.month,
    (date.day :> int),
    Hour.to_int time.hour,
    Minute.to_int time.minute )

let le a b = compare a b <> GT
let print2 = Show.(pair datetime datetime)
let print3 (a, b, c) = Show.(list datetime [ a; b; c ])
let print_ints (y, m, d) = Printf.sprintf "%d-%d-%d" y m d
let date (year, month, day) = Result.get_ok (make_date ~year ~month ~day)

let index = function
  | Monday -> 0
  | Tuesday -> 1
  | Wednesday -> 2
  | Thursday -> 3
  | Friday -> 4
  | Saturday -> 5
  | Sunday -> 6

let utf_8_text =
  let char =
    G.oneof
      [
        G.map (String.make 1) Gen.visible;
        G.oneof_list [ "à"; "é"; "ò"; "’"; "€"; "🎉" ];
      ]
  in
  let word = G.map (String.concat "") (G.list_size (G.int_range 1 12) char) in
  G.map
    (fun words ->
      Option.get (Rsvp.Domain.Text.parse (String.concat "\n " words)))
    (G.list_size (G.int_range 1 12) word)

let events =
  G.list_size (G.int_range 0 3)
    G.(
      let+ e = Gen.event
      and+ id = Gen.id
      and+ title = utf_8_text
      and+ venue = utf_8_text
      and+ description = option utf_8_text in
      ({
         e with
         id = Rsvp.Domain.Event.Id id;
         title = Gen.english title;
         venue;
         description = Option.map Gen.english description;
       }
        : Rsvp.Domain.Event.id Rsvp.Domain.Event.t))

let print_events = Show.list (fun (e : _ Rsvp.Domain.Event.t) -> Show.event e)

let wedding title =
  let at hour minute =
    Result.get_ok (make_datetime ~year:2027 ~month:6 ~day:12 ~hour ~minute)
  in
  {
    (G.generate1 Gen.event) with
    id = Rsvp.Domain.Event.Id 1;
    title = Gen.english (Option.get (Rsvp.Domain.Text.parse title));
    schedule = make_span (at 14 30) (at 23 0);
  }

let text t = Rsvp.Domain.Text.local En_gb t

let ics =
  Rsvp.Page.Calendar.file Rsvp.Lang.en_gb Rsvp.Page.Calendar.london
    ~origin:(Uri.of_string "https://wedding.example")
    ~now:0.

let lines file =
  List.map
    (fun l -> String.sub l 0 (String.length l - 1))
    (List.filter (( <> ) "") (String.split_on_char '\n' file))

let unfold file =
  List.rev
    (List.fold_left
       (fun acc line ->
         match (acc, String.starts_with ~prefix:" " line) with
         | last :: rest, true ->
             (last ^ String.sub line 1 (String.length line - 1)) :: rest
         | _ -> line :: acc)
       [] (lines file))

let unescape s =
  let rec chars = function
    | '\\' :: 'n' :: rest -> '\n' :: chars rest
    | '\\' :: c :: rest -> c :: chars rest
    | c :: rest -> c :: chars rest
    | [] -> []
  in
  String.of_seq (List.to_seq (chars (List.of_seq (String.to_seq s))))

let rec vevents = function
  | "BEGIN:VEVENT" :: rest ->
      let rec body = function
        | "END:VEVENT" :: _ | [] -> []
        | line :: lines -> line :: body lines
      in
      body rest :: vevents rest
  | _ :: rest -> vevents rest
  | [] -> []

let value name lines =
  List.find_map
    (fun line ->
      match String.index_opt line ':' with
      | Some i
        when List.hd (String.split_on_char ';' (String.sub line 0 i)) = name ->
          Some (unescape (String.sub line (i + 1) (String.length line - i - 1)))
      | _ -> None)
    lines

let suite =
  suite "Domain.Calendar"
    [
      property "compare is reflexive" ~print:Show.datetime Gen.datetime
        (fun a -> compare a a = Eq);
      property "compare is antisymmetric" ~print:print2
        G.(pair Gen.datetime Gen.datetime)
        (fun (a, b) ->
          match (compare a b, compare b a) with
          | LT, GT | GT, LT | Eq, Eq -> true
          | _ -> false);
      property "compare is transitive" ~print:print3
        G.(triple Gen.datetime Gen.datetime Gen.datetime)
        (fun (a, b, c) -> (not (le a b && le b c)) || le a c);
      property "compare is lexicographic on (y, m, d, h, min)" ~print:print2
        G.(pair Gen.datetime Gen.datetime)
        (fun (a, b) ->
          compare a b = compare_result_of_int (Stdlib.compare (ints a) (ints b)));
      property "make_span orders its endpoints" ~print:print2
        G.(pair Gen.datetime Gen.datetime)
        (fun (a, b) ->
          let s = make_span a b in
          le s.from s.until);
      property "make_span is symmetric" ~print:print2
        G.(pair Gen.datetime Gen.datetime)
        (fun (a, b) -> make_span a b = make_span b a);
      property "valid dates keep their components" ~print:print_ints
        Gen.date_ints (fun (year, month, day) ->
          match make_date ~year ~month ~day with
          | Ok d ->
              (Year.to_int d.year, Month.to_int d.month, (d.day :> int))
              = (year, month, day)
          | Error _ -> false);
      property "the day after a date is one day later" ~print:print_ints
        Gen.date_ints (fun (year, month, day) ->
          let next =
            if day < Gen.days_in_month year month then (year, month, day + 1)
            else if month < 12 then (year, month + 1, 1)
            else (year + 1, 1, 1)
          in
          (year, month, day) = (9999, 12, 31)
          || days (date (year, month, day)) (date next) = 1);
      property "days between dates agree with their weekdays" ~print:print2
        G.(pair Gen.datetime Gen.datetime)
        (fun (a, b) ->
          let mod7 n = ((n mod 7) + 7) mod 7 in
          mod7 (days a.date b.date)
          = mod7 (index (weekday b.date) - index (weekday a.date)));
      property "days beyond the month are rejected" ~print:print_ints
        G.(
          let* year, month, _ = Gen.date_ints in
          let+ extra = int_range 1 40 in
          (year, month, Gen.days_in_month year month + extra))
        (fun (year, month, day) ->
          make_date ~year ~month ~day = Error (BadDay day));
      case "out-of-range components are rejected, not wrapped" (fun () ->
          Check.all
            [
              Check.error (make_date ~year:2026 ~month:13 ~day:1);
              Check.error (make_date ~year:2026 ~month:0 ~day:1);
              Check.error (make_date ~year:2026 ~month:1 ~day:0);
              Check.error (make_date ~year:2026 ~month:2 ~day:29);
              Check.ok (make_date ~year:2028 ~month:2 ~day:29);
              Check.error (make_time ~hour:24 ~minute:0);
              Check.error (make_time ~hour:0 ~minute:60);
            ]);
      property "wire datetime round-trips" ~print:Show.datetime Gen.datetime
        (fun dt -> W.codec.decode (W.codec.encode dt) = Ok dt);
      property "wire span round-trips" ~print:Show.span Gen.span (fun s ->
          W.span_codec.decode (W.span_codec.encode s) = Ok s);
      case "wire format is datetime-local and canonical" (fun () ->
          let canonical s =
            Result.fold ~error:(Fun.const false)
              ~ok:(fun v -> W.codec.encode v = s)
              (W.codec.decode s)
          in
          Check.all
            (List.map
               (fun (s, expected) ->
                 Check.holds
                   (Printf.sprintf "%S canonical should be %b" s expected)
                   (canonical s = expected))
               [
                 ("2026-11-03T13:33", true);
                 ("2026-01-03T01:03", true);
                 ("2026-1-03T13:33", false);
                 ("2026-11-3T13:33", false);
                 ("2026-11-03T13:33:00", false);
                 ("2026-02-30T13:33", false);
               ]));
      property "every line ends in CRLF, fits 75 octets and splits no character"
        ~print:print_events events (fun es ->
          let file = ics es in
          String.ends_with ~suffix:"\r\n" file
          && List.for_all
               (String.ends_with ~suffix:"\r")
               (List.filter (( <> ) "") (String.split_on_char '\n' file))
          && List.for_all
               (fun l -> String.length l <= 75 && String.is_valid_utf_8 l)
               (lines file));
      property "unfolded and unescaped, each event gives back its text"
        ~print:print_events events (fun es ->
          List.map
            (fun b ->
              (value "SUMMARY" b, value "LOCATION" b, value "DESCRIPTION" b))
            (vevents (unfold (ics es)))
          = List.map
              (fun (e : _ Rsvp.Domain.Event.t) ->
                ( Some (text e.title),
                  Some (Rsvp.Page.Record.Event.location e),
                  Option.map text e.description ))
              es);
      property "every event has a UID, a start, an end and a summary"
        ~print:print_events events (fun es ->
          let blocks = vevents (unfold (ics es)) in
          List.length blocks = List.length es
          && List.for_all
               (fun b ->
                 List.for_all
                   (fun name -> Option.is_some (value name b))
                   [ "UID"; "DTSTART"; "DTEND"; "SUMMARY" ])
               blocks);
      case "text escapes backslashes, semicolons, commas and line breaks"
        (fun () ->
          Check.holds "escaped summary"
            (List.mem "SUMMARY:a\\\\b\\;c\\,d\\ne"
               (unfold (ics [ wedding "a\\b;c,d\r\ne" ]))));
      case "london times are local to Europe/London" (fun () ->
          let file = unfold (ics [ wedding "Wedding" ]) in
          Check.all
            (List.map
               (fun line -> Check.holds line (List.mem line file))
               [
                 "TZID:Europe/London";
                 "DTSTART;TZID=Europe/London:20270612T143000";
                 "DTEND;TZID=Europe/London:20270612T230000";
               ]));
    ]
