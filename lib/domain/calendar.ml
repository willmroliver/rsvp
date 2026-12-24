module Year =
  Proof.Ints.Bounded
    (struct
      let min = 1
      let max = 9999
    end)
    ()

module Month = struct
  type t =
    | January
    | February
    | March
    | April
    | May
    | June
    | July
    | August
    | September
    | October
    | November
    | December

  let all =
    [
      January;
      February;
      March;
      April;
      May;
      June;
      July;
      August;
      September;
      October;
      November;
      December;
    ]

  let to_int = function
    | January -> 1
    | February -> 2
    | March -> 3
    | April -> 4
    | May -> 5
    | June -> 6
    | July -> 7
    | August -> 8
    | September -> 9
    | October -> 10
    | November -> 11
    | December -> 12

  let of_int n = List.find_opt (fun m -> to_int m = n) all
end

module Hour =
  Proof.Ints.Bounded
    (struct
      let min = 0
      let max = 23
    end)
    ()

module Minute =
  Proof.Ints.Bounded
    (struct
      let min = 0
      let max = 59
    end)
    ()

type day = int
type date = { year : Year.t; month : Month.t; day : day }
type time = { hour : Hour.t; minute : Minute.t }
type datetime = { date : date; time : time }

type error =
  | BadYear of int
  | BadMonth of int
  | BadDay of int
  | BadHour of int
  | BadMinute of int

open Result.Syntax

let parse of_int err v = Option.to_result ~none:(err v) (of_int v)

let days_in_month year (month : Month.t) =
  let y = Year.to_int year in
  match month with
  | February ->
      if (y mod 4 = 0 && y mod 100 <> 0) || y mod 400 = 0 then 29 else 28
  | April | June | September | November -> 30
  | January | March | May | July | August | October | December -> 31

let make_date ~year ~month ~day =
  let* year = parse Year.of_int (fun v -> BadYear v) year in
  let* month = parse Month.of_int (fun v -> BadMonth v) month in
  if 1 <= day && day <= days_in_month year month then Ok { year; month; day }
  else Error (BadDay day)

let make_time ~hour ~minute =
  let* hour = parse Hour.of_int (fun v -> BadHour v) hour in
  let* minute = parse Minute.of_int (fun v -> BadMinute v) minute in
  Ok { hour; minute }

let at date time = { date; time }

let make_datetime ~year ~month ~day ~hour ~minute =
  let* date = make_date ~year ~month ~day in
  let* time = make_time ~hour ~minute in
  Ok (at date time)

type compare_result = LT | Eq | GT

let compare_result_of_int v = if v < 0 then LT else if v > 0 then GT else Eq

let compare (a : datetime) (b : datetime) =
  let ints { date; time } =
    [
      Year.to_int date.year;
      Month.to_int date.month;
      date.day;
      Hour.to_int time.hour;
      Minute.to_int time.minute;
    ]
  in
  compare_result_of_int @@ List.compare Int.compare (ints a) (ints b)

type span = { from : datetime; until : datetime }

let make_span dt0 dt1 =
  match compare dt0 dt1 with
  | LT | Eq -> { from = dt0; until = dt1 }
  | GT -> { from = dt1; until = dt0 }

type weekday =
  | Monday
  | Tuesday
  | Wednesday
  | Thursday
  | Friday
  | Saturday
  | Sunday

let weekday { year; month; day } =
  let m = Month.to_int month in
  let y = Year.to_int year - if m < 3 then 1 else 0 in
  let offset = List.nth [ 0; 3; 2; 5; 0; 3; 5; 1; 4; 6; 2; 4 ] (m - 1) in
  List.nth
    [ Sunday; Monday; Tuesday; Wednesday; Thursday; Friday; Saturday ]
    ((y + (y / 4) - (y / 100) + (y / 400) + offset + day) mod 7)

let ordinal { year; month; day } =
  let m = Month.to_int month in
  let y = Year.to_int year - if m < 3 then 1 else 0 in
  (365 * y) + (y / 4) - (y / 100) + (y / 400)
  + (((153 * ((m + 9) mod 12)) + 2) / 5)
  + day

let days a b = ordinal b - ordinal a
