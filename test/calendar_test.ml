open Harness
open Rsvp.Domain.Calendar
module G = QCheck2.Gen
module W = Rsvp.Wire.Strings.Calendar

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
    ]
