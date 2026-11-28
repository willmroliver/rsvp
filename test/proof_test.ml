open Harness
open Rsvp.Platform.Proof.Strings
module G = QCheck2.Gen

let print = Show.string

let refines refine pred s =
  match refine (of_string s) with
  | Some p -> pred s && to_string p = s
  | None -> not (pred s)

let is_alpha = function 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false
let is_digit = function '0' .. '9' -> true | _ -> false

let chars =
  G.(
    string_size ~gen:(oneof [ Gen.alpha; Gen.digit; printable ]) (int_range 0 8))

let suite =
  suite "Platform.Proof.Strings"
    [
      property "to_string inverts of_string" ~print G.string_printable (fun s ->
          to_string (of_string s) = s);
      property "non_empty" ~print chars (refines non_empty (( <> ) ""));
      property "alpha" ~print chars (refines alpha (String.for_all is_alpha));
      property "numeric" ~print chars
        (refines numeric (String.for_all is_digit));
      property "alpha_numeric" ~print chars
        (refines alpha_numeric
           (String.for_all (fun c -> is_alpha c || is_digit c)));
    ]
