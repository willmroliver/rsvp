open Harness
open Rsvp
open Wire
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
let line_1 = Address.Model.name Line1
let post_code = Address.Model.name PostCode
let email = Guest.Model.name Email
let first_name = Guest.Model.name FirstName
let guest_fields = Guest.encode (QCheck2.Gen.generate1 Gen.guest)

let suite =
  suite "Wire"
    [
      property "int round-trips" G.int (round_trips Basic.int_codec);
      property "int rejects non-numerals" ~print:Show.string
        (Gen.between 1 8 Gen.lower) (fun s ->
          Result.is_error (Basic.int_codec.decode s));
      injective "status" Rsvp.status_codec Domain.Rsvp.statuses;
      injective "question kind" Question.Kind.codec Question.Kind.all;
      property "optional text treats blank as absent" ~print:Show.string
        G.(map (fun n -> String.make n ' ') (int_range 0 5))
        (fun s -> (Basic.optional Basic.text_codec).decode s = Ok None);
      property "guest round-trips" ~print:Show.guest Gen.guest
        (decodes Guest.decode Guest.encode);
      property "household settings round-trip with their address"
        ~print:Show.settings Gen.settings
        (decodes Household.decode Household.encode);
      property "event round-trips with its venue" ~print:Show.event Gen.event
        (decodes Event.decode Event.encode);
      property "question round-trips, whatever its kind" ~print:Show.question
        Gen.draft_question
        (decodes Question.decode Question.encode);
      case "an event needs a complete address" (fun () ->
          let fields =
            Event.encode (QCheck2.Gen.generate1 Gen.event)
            |> List.map (fun (k, v) ->
                if k = line_1 || k = post_code then (k, "") else (k, v))
          in
          Check.equal ~pp:(Show.list Fun.id) ~expected:[ line_1; post_code ]
            (errors_for fields Event.decode));
      case "a choice question needs options" (fun () ->
          Check.equal ~pp:(Show.list Fun.id) ~expected:[ Question.Name.options ]
            (errors_for
               [
                 (Question.Name.prompt, "Main?");
                 (Question.Name.kind, Question.Kind.codec.encode One);
                 (Question.Name.options, " \n ");
               ]
               Question.decode));
      case "decode errors name only the offending fields" (fun () ->
          let replace k v = (k, v) :: List.remove_assoc k guest_fields in
          Check.all
            [
              Check.equal ~pp:(Show.list Fun.id) ~expected:[ email ]
                (errors_for (replace email "not-an-email") Guest.decode);
              Check.equal ~pp:(Show.list Fun.id) ~expected:[ first_name ]
                (errors_for (replace first_name "   ") Guest.decode);
              Check.equal ~pp:(Show.list Fun.id) ~expected:[ "surprise" ]
                (errors_for (("surprise", "!") :: guest_fields) Guest.decode);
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
