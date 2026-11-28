open Harness
module Lists = Rsvp.Platform.Proof.Lists
open Rsvp.Domain
module G = QCheck2.Gen

let event = Event.Id 1

let form questions : Form.id Form.form =
  {
    id = Form.Id 1;
    owner = Event event;
    builtin = None;
    title = Option.get (Text.parse "Dinner");
    questions;
  }

let scenario =
  let open G in
  let* h = Gen.invited [ event ] in
  let* asks = bool in
  let* q = Gen.question (Question.Id 1) in
  let+ coming =
    flatten_list (List.map (fun _ -> bool) (Lists.to_list h.users))
  in
  let responses =
    List.map2
      (fun (u : _ User.user) yes ->
        ({ user = u.id; event; status = (if yes then Coming else NotComing) }
          : Rsvp.response))
      (Lists.to_list h.users) coming
  in
  (h, [ form (if asks then [ q ] else []) ], responses)

let ids (h : Household.t) =
  List.map (fun (u : _ User.user) -> u.id) (Lists.to_list h.users)

let suite =
  suite "Domain.Welcome"
    [
      property "the welcome starts with a greeting and ends with a review"
        scenario (fun (h, forms, rs) ->
          let steps = Welcome.steps h forms rs in
          List.hd steps = Welcome.Greeting
          && List.hd (List.rev steps) = Welcome.Review
          && List.mem Welcome.Address steps);
      property "everyone answers whether they're coming and about themselves"
        scenario (fun (h, forms, rs) ->
          let steps = Welcome.steps h forms rs in
          List.for_all
            (fun u ->
              List.mem (Welcome.Attending u) steps
              && List.mem (Welcome.About u) steps)
            (ids h));
      property
        "questions are asked exactly of people coming to an event with some"
        scenario (fun (h, forms, rs) ->
          let steps = Welcome.steps h forms rs in
          List.for_all
            (fun u ->
              List.mem (Welcome.Asking u) steps
              = List.exists
                  (fun (r : Rsvp.response) ->
                    r.user = u && r.status = Coming
                    && Form.asked_at r.event forms <> [])
                  rs)
            (ids h));
      property "the expected steps include every step so far, in the same place"
        scenario (fun (h, forms, rs) ->
          let steps = Welcome.steps h forms rs in
          List.for_all (fun s -> List.mem s (Welcome.expected h forms [])) steps
          && List.for_all
               (fun s ->
                 Welcome.position s (Welcome.expected h forms rs)
                 = Welcome.position s steps)
               steps);
      property "going on then back returns to the same step" scenario
        (fun (h, forms, rs) ->
          let steps = Welcome.steps h forms rs in
          List.for_all
            (fun s ->
              match Welcome.after s steps with
              | Some next -> Welcome.before next steps = Some s
              | None -> s = Welcome.Review)
            steps);
    ]
