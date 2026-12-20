open Domain.Calendar
open Platform.Encoding.Codec

let error_to_string = function
  | BadYear v -> Printf.sprintf "year %d out of range" v
  | BadMonth v -> Printf.sprintf "month %d out of range" v
  | BadDay v -> Printf.sprintf "day %d not in month" v
  | BadHour v -> Printf.sprintf "hour %d out of range" v
  | BadMinute v -> Printf.sprintf "minute %d out of range" v

let codec =
  {
    encode =
      (fun { date; time } ->
        Printf.sprintf "%04d-%02d-%02dT%02d:%02d" (Year.to_int date.year)
          (Month.to_int date.month)
          (date.day :> int)
          (Hour.to_int time.hour)
          (Minute.to_int time.minute));
    decode =
      (fun v ->
        Scanf.sscanf_opt v "%4d-%2d-%2dT%2d:%2d%!"
          (fun year month day hour minute ->
            make_datetime ~year ~month ~day ~hour ~minute
            |> Result.map_error error_to_string)
        |> Option.value ~default:(Error ("not a datetime: " ^ v)));
  }

let span_codec =
  {
    encode = (fun { from; until } -> [ codec.encode from; codec.encode until ]);
    decode =
      (function
      | [ a; b ] ->
          let ( let+ ) a f = Result.map f a in
          let ( and+ ) a b =
            match (a, b) with
            | Ok a, Ok b -> Ok (a, b)
            | Ok _, Error e | Error e, Ok _ -> Error e
            | Error e, Error f -> Error (e ^ ", " ^ f)
          in

          let+ a = codec.decode a and+ b = codec.decode b in
          make_span a b
      | vs ->
          Error (Printf.sprintf "expected 2 datetimes, got %d" (List.length vs)));
  }
