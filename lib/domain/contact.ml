open Platform.Proof.Strings

type email = Email of string_proof trimmed non_empty lowercase t

type email_error =
  | EmailEmpty
  | EmailMissingAt
  | EmailBadSymbol of char * int
  | EmailBadDomain

let ( let* ) = Result.bind
let require cond err = if cond then Ok () else Error err

let first_bad allowed s =
  String.to_seqi s
  |> Seq.find (fun (i, c) -> not (allowed i c))
  |> Option.map (fun (i, c) -> (c, i))

let valid_domain d =
  let n = String.length d in
  n > 2 && String.contains d '.' && d.[0] <> '.' && d.[n - 1] <> '.'

let parse_email raw =
  let* ne =
    Option.to_result ~none:EmailEmpty (non_empty @@ trim @@ of_string raw)
  in
  let s = to_string ne in
  let* at = Option.to_result ~none:EmailMissingAt (String.index_opt s '@') in
  let* () =
    match first_bad (fun i c -> c > ' ' && (c <> '@' || i = at)) s with
    | Some (c, i) -> Error (EmailBadSymbol (c, i))
    | None -> Ok ()
  in
  let* () = require (at > 0) (EmailBadSymbol ('@', at)) in
  let domain = String.sub s (at + 1) (String.length s - at - 1) in
  let* () = require (valid_domain domain) EmailBadDomain in
  Ok (Email (lowercase ne))

let email_to_string (Email e) = to_string e

type mobile = Mobile of string_proof trimmed non_empty t

type mobile_error =
  | MobileEmpty
  | MobileBadSymbol of char * int
  | MobileLength of int

let is_digit = function '0' .. '9' -> true | _ -> false

let parse_mobile raw =
  let* ne =
    Option.to_result ~none:MobileEmpty (non_empty @@ trim @@ of_string raw)
  in
  let s = to_string ne in
  let allowed i c = is_digit c || c = ' ' || c = '-' || (c = '+' && i = 0) in
  let* () =
    match first_bad allowed s with
    | Some (c, i) -> Error (MobileBadSymbol (c, i))
    | None -> Ok ()
  in
  let digits =
    String.fold_left (fun n c -> if is_digit c then n + 1 else n) 0 s
  in
  let* () = require (7 <= digits && digits <= 15) (MobileLength digits) in
  Ok (Mobile ne)

let mobile_to_string (Mobile m) = to_string m
