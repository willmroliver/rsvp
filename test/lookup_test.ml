open Harness
module Lists = Proof.Lists
open Domain
module G = QCheck2.Gen

let replies =
  let open G in
  let* h = Gen.household in
  let* event = Gen.event in
  let+ attendings =
    flatten_list
      (List.map
         (fun (u : User.t) ->
           map
             (fun response ->
               ({
                  user = u;
                  event = { event with id = Event.Id.of_int 1 };
                  response;
                }
                 : Event.user))
             (option (oneof_list Event.responses)))
         (Lists.to_list h.users))
  in
  (h, attendings)

let ids users = List.map (fun (u : User.t) -> u.id) users

let suite =
  suite "Domain lookups"
    [
      property "accepted is exactly the people who accepted" replies
        (fun (_, attendings) ->
          Event.accepted attendings
          = List.filter_map
              (fun (r : Event.user) ->
                match r.response with Some Accepted -> Some r.user | _ -> None)
              attendings);
      property "the tally counts every guest once" replies
        (fun (_, attendings) ->
          List.fold_left ( + ) 0 (List.map snd (Event.tally attendings))
          = List.length attendings);
      property "people are placed within their household, strangers nowhere"
        replies (fun (h, _) ->
          let users = Household.users [ h ] in
          let placed =
            Household.within [ h ] (fun (u : User.t) -> u.id) users
          in
          List.map snd placed = users
          && List.for_all (fun ((x : Household.t), _) -> x.id = h.id) placed
          && Household.within [ h ] Fun.id [ User.Id.of_int 999 ] = []);
      property "an answer is found by its person and question, and only those"
        replies (fun (h, _) ->
          let q n = Form.Question.Id.of_int n in
          let answer (u : User.t) n =
            Form.Answer.Answer
              {
                user = u.id;
                question = q n;
                kind = Free;
                value = Text.parse "Hi";
              }
          in
          let users = Lists.to_list h.users in
          let all =
            List.concat_map (fun u -> [ answer u 1; answer u 2 ]) users
          in
          List.for_all
            (fun (u : User.t) ->
              List.for_all
                (fun n ->
                  Option.map
                    (fun a -> (Form.Answer.user a, Form.Answer.question a))
                    (Form.Answer.find u.id (q n) all)
                  = Some (u.id, q n))
                [ 1; 2 ]
              && Form.Answer.find u.id (q 3) all = None)
            users);
      property "grouping keeps every item, under one key per group, in order"
        G.(list_size (int_range 0 20) (int_range 0 4))
        (fun l ->
          let groups = Lists.group (fun x -> x mod 3) l in
          let keys =
            List.map (fun (g : _ Lists.non_empty) -> g.head mod 3) groups
          in
          List.sort compare (List.concat_map Lists.to_list groups)
          = List.sort compare l
          && List.for_all
               (fun (g : _ Lists.non_empty) ->
                 List.for_all
                   (fun x -> x mod 3 = g.head mod 3)
                   (Lists.to_list g))
               groups
          && List.length (List.sort_uniq compare keys) = List.length keys
          && keys
             = List.fold_left
                 (fun seen x ->
                   if List.mem (x mod 3) seen then seen else seen @ [ x mod 3 ])
                 [] l);
    ]
