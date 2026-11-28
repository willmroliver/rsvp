open Harness
open Rsvp
module Codec = Platform.Encoding.Codec
module G = QCheck2.Gen

let round_trips (c : (_, _, _) Codec.t) v = c.decode (c.encode v) = Ok v
let int_codec = Platform.Encoding.Field.int_codec

let non_empty_codec : (_, string, string) Codec.t =
  {
    encode = Platform.Proof.Strings.to_string;
    decode =
      (fun s ->
        Platform.Proof.Strings.(non_empty @@ of_string s)
        |> Option.to_result ~none:s);
  }

let suite =
  suite "Platform.Encoding.Codec"
    [
      property "identity round-trips" G.string_printable
        (round_trips Codec.identity);
      property "map round-trips through an isomorphism"
        (G.map (fun i -> Domain.User.Id i) G.int)
        (round_trips
           (Codec.map Domain.User.id_to_int
              (fun i -> Domain.User.Id i)
              int_codec));
      property "product round-trips componentwise"
        G.(pair int string_printable)
        (round_trips (Codec.product int_codec Codec.identity));
      property "maybe round-trips when the inner image excludes none"
        (G.option Gen.non_empty)
        (round_trips (Codec.maybe ~none:"" non_empty_codec));
      property "list round-trips, preserving order"
        G.(list_size (int_range 0 10) int)
        (round_trips (Codec.list int_codec));
      case "list reports every failing element, in order" (fun () ->
          match (Codec.list int_codec).decode [ "1"; "x"; "2"; "y" ] with
          | Error es ->
              Check.equal ~pp:(Show.list Fun.id)
                ~expected:[ "not a number: x"; "not a number: y" ]
                (Platform.Proof.Lists.to_list es)
          | Ok _ -> Fail "expected Error");
      case "const accepts only its constant" (fun () ->
          let c = Codec.const Codec.identity "action" Fun.id in
          Check.all
            [
              Check.equal ~expected:"action" (c.encode ());
              Check.ok (c.decode "action");
              Check.error (c.decode "other");
            ]);
    ]
