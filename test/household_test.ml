open Harness
module Lists = Rsvp.Platform.Proof.Lists
module Address_wire = Rsvp.Wire.Address
open Rsvp.Domain
module G = QCheck2.Gen

let users n = List.init n (fun i -> Gen.with_id (i + 1) (G.generate1 Gen.user))
let settings seats = { (G.generate1 Gen.settings) with seats = Gen.seats seats }
let make seats n = Household.make (Household.Id 1) (settings seats) (users n) []
let sizes = G.(pair (int_range 1 12) (int_range 0 14))

let suite =
  suite "Domain.Household"
    [
      property "fits exactly when its guests fill no more than the seats"
        ~print:Show.(pair string_of_int string_of_int)
        sizes
        (fun (seats, n) ->
          Option.is_some (make seats n) = (n >= 1 && n <= seats));
      property "a guest can join exactly when a seat is free"
        ~print:Show.(pair string_of_int string_of_int)
        sizes
        (fun (seats, n) ->
          match make seats n with
          | Some h ->
              Option.is_some (Household.join h (G.generate1 Gen.user))
              = (n < seats)
          | None -> true);
      property "shrinking below the guests is refused"
        ~print:Show.(pair string_of_int string_of_int)
        G.(pair (int_range 1 6) (int_range 1 12))
        (fun (n, seats) ->
          let h = Option.get (make 12 n) in
          Option.is_some (Household.update h (settings seats)) = (seats >= n));
      case "a new household seats only its first guest" (fun () ->
          Check.equal ~pp:string_of_int ~expected:1
            (Household.Seats.to_int Household.default.seats));
      property "its guests are recognised, others are not" Gen.household
        (fun h ->
          List.for_all
            (fun (g : _ User.user) -> Option.is_some (Household.user h g.id))
            (Lists.to_list h.users)
          && Option.is_none (Household.user h (User.Id 999)));
      property "completeness names exactly the missing required lines"
        Gen.partial (fun a ->
          let missing =
            List.filter_map
              (fun (f, v) -> if Option.is_none v then Some f else None)
              [
                (Address_wire.Model.name Line1, a.line_1);
                (Address_wire.Model.name PostCode, a.post_code);
              ]
          in
          match Address.complete a with
          | Ok _ -> missing = []
          | Error fs ->
              List.map
                (fun (Address.Any f) -> Address_wire.Model.name f)
                (Lists.to_list fs)
              = missing);
      property "an address is all or nothing" Gen.partial (fun a ->
          let blank =
            List.for_all Option.is_none
              [ a.line_1; a.line_2; a.city; a.country; a.post_code ]
          in
          match Address.all_or_nothing a with
          | Ok None -> blank
          | Ok (Some _) -> Option.is_some a.line_1 && Option.is_some a.post_code
          | Error _ ->
              (not blank)
              && (Option.is_none a.line_1 || Option.is_none a.post_code));
      property
        "removing the last user empties the household; otherwise one fewer \
         remains"
        G.(int_range 1 6)
        (fun n ->
          let h = Option.get (make 12 n) in
          let first = (List.hd (Lists.to_list h.users) : _ User.user).id in
          match Household.remove h first with
          | Some Emptied -> n = 1
          | Some (Remains rest) ->
              n > 1
              && Household.size rest = n - 1
              && Option.is_none (Household.user rest first)
          | None -> false);
      property "removing someone outside the household is refused" Gen.household
        (fun h -> Option.is_none (Household.remove h (User.Id 999)));
    ]
