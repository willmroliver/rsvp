open Harness
module Lists = Rsvp.Platform.Proof.Lists
module Address_wire = Rsvp.Wire.Address
open Rsvp.Domain
module G = QCheck2.Gen

let users n = List.init n (fun i -> Gen.with_id (i + 1) (G.generate1 Gen.user))

let make n =
  Household.make (Household.Id 1) (G.generate1 Gen.settings) (users n)

let suite =
  suite "Domain.Household"
    [
      property "a household is made exactly when it has a guest"
        ~print:string_of_int
        G.(int_range 0 14)
        (fun n -> Option.is_some (make n) = (n >= 1));
      property "its guests are recognised, others are not" Gen.household
        (fun h ->
          List.for_all
            (fun (g : _ User.t) -> Option.is_some (Household.user h g.id))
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
          let h = Option.get (make n) in
          let first = (List.hd (Lists.to_list h.users) : _ User.t).id in
          match Household.remove h first with
          | Some Emptied -> n = 1
          | Some (Remains rest) ->
              n > 1
              && Lists.length rest.users = n - 1
              && Option.is_none (Household.user rest first)
          | None -> false);
      property "removing someone outside the household is refused" Gen.household
        (fun h -> Option.is_none (Household.remove h (User.Id 999)));
    ]
