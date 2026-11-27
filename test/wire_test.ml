open Harness
open Rsvp
open Wire.Strings
module G = QCheck2.Gen
module E = Common.Error

let round_trips (c : (_, _, _) Tool.Codec.t) v = c.decode (c.encode v) = Ok v
let decodes decode encode v = decode (encode v) = Ok v

let injective name (c : (_, string, _) Tool.Codec.t) all =
  case (name ^ " is injective and round-trips") (fun () ->
      let encoded = List.map c.encode all in
      Check.all
        [
          Check.equal ~pp:string_of_int ~expected:(List.length all)
            (List.length @@ List.sort_uniq String.compare encoded);
          Check.holds "some value fails to round-trip"
            (List.for_all (round_trips c) all);
        ])

let errors_for fields decode =
  match decode fields with
  | Ok _ -> []
  | Error es -> List.map (fun (e : E.t) -> e.field) (Proof.Lists.to_list es)

let listing = Common.Listing.decode
let user_fields = User.Model.encode (QCheck2.Gen.generate1 Gen.user)

let suite =
  suite "Wire.Strings"
    [
      property "int round-trips" G.int (round_trips Basic.int_codec);
      property "int rejects non-numerals" ~print:Show.string
        (Gen.between 1 8 Gen.lower) (fun s ->
          Result.is_error (Basic.int_codec.decode s));
      injective "status" Rsvp.status_codec Domain.Rsvp.statuses;
      injective "transport" Requirement.transport_codec
        Domain.Requirement.transports;
      injective "diet" Requirement.diet_codec Domain.Requirement.diets;
      injective "allergen" Requirement.allergen_codec
        Domain.Requirement.all_allergens;
      property "allergen sets round-trip as canonical lists" Gen.allergens
        (round_trips Requirement.allergens_codec);
      property "optional text treats blank as absent" ~print:Show.string
        G.(map (fun n -> String.make n ' ') (int_range 0 5))
        (fun s -> (Basic.optional Basic.text_codec).decode s = Ok None);
      property "user round-trips" ~print:Show.user Gen.user
        (decodes User.decode User.Model.encode);
      property "rsvp round-trips" ~print:Show.rsvp Gen.rsvp
        (decodes Rsvp.decode Rsvp.Model.encode);
      property "address round-trips" ~print:Show.address Gen.address
        (decodes Location.decode Location.Model.encode);
      property "event round-trips" ~print:Show.event Gen.event
        (decodes Event.decode Event.Model.encode);
      case "decode errors name only the offending fields" (fun () ->
          let replace k v = (k, v) :: List.remove_assoc k user_fields in
          Check.all
            [
              Check.equal ~pp:(Show.list Fun.id) ~expected:[ "email" ]
                (errors_for (replace "email" "not-an-email") User.decode);
              Check.equal ~pp:(Show.list Fun.id) ~expected:[ "first_name" ]
                (errors_for (replace "first_name" "   ") User.decode);
              Check.equal ~pp:(Show.list Fun.id) ~expected:[ "surprise" ]
                (errors_for (("surprise", "!") :: user_fields) User.decode);
              Check.equal ~pp:(Show.list Fun.id)
                ~expected:[ "first_name"; "last_name" ]
                (errors_for
                   (List.filter
                      (fun (k, _) -> k <> "first_name" && k <> "last_name")
                      user_fields)
                   User.decode);
            ]);
      property "listing decodes bounded offset and limit"
        G.(pair (int_range 0 10_000) (int_range 1 100))
        (fun (off, lim) ->
          let fields =
            [ ("from", string_of_int off); ("size", string_of_int lim) ]
          in
          Result.map Common.Listing.encode (listing fields) = Ok fields);
      case "listing defaults when absent" (fun () ->
          Check.equal ~expected:(Ok Core.Common.Listing.default) (listing []));
      case "listing rejects out-of-range and unknown parameters" (fun () ->
          Check.all
            [
              Check.error (listing [ ("size", "0") ]);
              Check.error (listing [ ("size", "101") ]);
              Check.error (listing [ ("from", "-1") ]);
              Check.error (listing [ ("page", "2") ]);
            ]);
    ]
