open Domain.Contact
open Platform.Encoding.Codec

let bad_symbol c i = Printf.sprintf "unexpected '%c' at position %d" c (i + 1)

let email_codec =
  {
    encode = email_to_string;
    decode =
      (fun v ->
        parse_email v
        |> Result.map_error (function
          | EmailEmpty -> "empty"
          | EmailMissingAt -> "missing @"
          | EmailBadSymbol (c, i) -> bad_symbol c i
          | EmailBadDomain -> "invalid domain"));
  }

let mobile_codec =
  {
    encode = mobile_to_string;
    decode =
      (fun v ->
        parse_mobile v
        |> Result.map_error (function
          | MobileEmpty -> "empty"
          | MobileBadSymbol (c, i) -> bad_symbol c i
          | MobileLength n -> Printf.sprintf "%d digits; expected 7 to 15" n));
  }
