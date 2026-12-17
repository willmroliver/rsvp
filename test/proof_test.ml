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

module Lists = Rsvp.Platform.Proof.Lists

let elements =
  G.map2 Lists.make G.nat_small (G.list_size (G.int_range 0 6) G.nat_small)

let rec walk = function
  | 0 -> Fun.id
  | n -> fun z -> Option.fold ~none:z ~some:(walk (n - 1)) (Lists.next z)

let focus =
  G.(
    let* l = elements in
    let+ n = int_range 0 (Lists.length l - 1) in
    walk n (Lists.first l))

let rec visit z =
  Lists.here z :: Option.fold ~none:[] ~some:visit (Lists.next z)

let lists =
  Harness.suite "Platform.Proof.Lists"
    [
      property "first and last put the whole list back" elements (fun l ->
          Lists.all (Lists.first l) = l && Lists.all (Lists.last l) = l);
      property "nothing comes before first or after last" elements (fun l ->
          Lists.previous (Lists.first l) = None
          && Lists.next (Lists.last l) = None);
      property "moving on from first visits every element in order" elements
        (fun l -> visit (Lists.first l) = Lists.to_list l);
      property "here reads what set wrote" (G.pair focus G.nat_small)
        (fun (z, x) -> Lists.here (Lists.set x z) = x);
      property "setting what is here changes nothing" focus (fun z ->
          Lists.set (Lists.here z) z = z);
      property "a second set replaces the first"
        (G.triple focus G.nat_small G.nat_small) (fun (z, x, y) ->
          Lists.set x (Lists.set y z) = Lists.set x z);
      property "moving keeps the whole list" focus (fun z ->
          Option.for_all (fun m -> Lists.all m = Lists.all z) (Lists.next z)
          && Option.for_all
               (fun m -> Lists.all m = Lists.all z)
               (Lists.previous z));
      property "previous undoes next, and next undoes previous" focus (fun z ->
          Option.for_all (fun m -> Lists.previous m = Some z) (Lists.next z)
          && Option.for_all (fun m -> Lists.next m = Some z) (Lists.previous z));
    ]
