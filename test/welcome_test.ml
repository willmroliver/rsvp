open Harness
module Lists = Proof.Lists
open Domain
module Wire_name = Wire.Welcome
module G = QCheck2.Gen

let form id questions : Form.(id t) =
  {
    id = Form.Id.of_int id;
    place = Alone;
    title = Gen.english (Option.get (Text.parse "Dinner"));
    questions;
  }

let invitation i =
  let open G in
  let* event = Gen.event in
  let* asks = bool in
  let+ q = Gen.question (Form.Question.Id.of_int i) in
  {
    event with
    id = Event.Id.of_int i;
    forms = [ form i (if asks then [ q ] else []) ];
  }

let person =
  let open G in
  let* user = Gen.profile in
  let* count = int_range 1 3 in
  let* events = flatten_list (List.init count (fun i -> invitation (i + 1))) in
  let+ response = oneof_list Event.responses in
  let user = Gen.with_id 1 user in
  ( user,
    List.map
      (fun event -> ({ user; event; response = None } : Event.user))
      events,
    response )

let blank user (Form.Question.Question q) =
  let value : type a. Form.((Choice.id, a) Question.kind) -> a = function
    | One cs -> cs.head.id
    | Many _ -> []
    | Free -> None
    | Photos -> []
  in
  Form.Answer.Answer
    { user; question = q.id; kind = q.kind; value = value q.kind }

let next response t =
  Welcome.next t
    ~respond:(fun _ -> Ok response)
    ~answers:(fun questions -> Ok (List.map (blank t.user.id) questions))
    ~profile:(Ok []) ~address:(Ok None)

let rec through response (t : Welcome.t) =
  t
  ::
  (match t.stage with
  | Replied { step = Confirm _; _ } -> []
  | _ -> through response (Result.get_ok (next response t)))

let journey (user, events, response) =
  through response (Option.get (Welcome.start user events))

let replied stages =
  List.find_map
    (fun (t : Welcome.t) ->
      match t.stage with
      | Replied { event_users; step } -> Some (event_users, step)
      | Attending _ -> None)
    stages

let asked stages =
  List.filter_map
    (fun (t : Welcome.t) ->
      match t.stage with
      | Attending focus -> Some (Lists.here focus).event.id
      | Replied _ -> None)
    stages

let suite =
  suite "Domain.Welcome"
    [
      property "the welcome starts only for someone invited who hasn't replied"
        person (fun (user, events, response) ->
          let replied =
            List.map
              (fun (r : Event.user) -> { r with response = Some response })
              events
          in
          Option.is_some (Welcome.start user events)
          && Option.is_none (Welcome.start user [])
          && Option.is_none (Welcome.start user replied));
      property "each invitation is asked on its own step, in order" person
        (fun ((_, events, _) as p) ->
          asked (journey p)
          = List.map (fun (r : Event.user) -> r.event.id) events);
      property "attending records the response given for every invitation"
        person (fun ((_, events, response) as p) ->
          match replied (journey p) with
          | Some (event_users, _) ->
              List.map
                (fun (r : Event.user) -> (r.event.id, r.response))
                (Lists.to_list event_users)
              = List.map
                  (fun (r : Event.user) -> (r.event.id, Some response))
                  events
          | None -> false);
      property "event questions are asked exactly of someone coming to them"
        person (fun ((_, events, response) as p) ->
          match replied (journey p) with
          | Some (_, step) ->
              (match step with Event_forms _ -> true | _ -> false)
              = (response = Accepted
                && List.exists
                     (fun (r : Event.user) ->
                       Form.questions r.event.forms <> [])
                     events)
          | None -> false);
      property
        "each stage is numbered one after the last, out of a total that \
         settles once every invitation is answered"
        person (fun p ->
          let stages = journey p in
          let numbers = List.map Welcome.progress stages in
          let last = fst (List.hd (List.rev numbers)) in
          List.map fst numbers
          = List.init (List.length numbers) (fun i -> i + 1)
          && List.for_all2
               (fun (t : Welcome.t) (_, total) ->
                 match t.stage with
                 | Replied _ -> total = last
                 | Attending _ -> total >= last)
               stages numbers);
      property "a journey names every stage it passes through, in order" person
        (fun p ->
          let stages = journey p in
          List.map Welcome.name stages
          = Welcome.journey (List.hd (List.rev stages)));
      property "going back from a stage returns the stage before it" person
        (fun p ->
          let stages = journey p in
          List.for_all2
            (fun (earlier : Welcome.t) later ->
              Option.map Wire_name.name (Welcome.back later)
              = Some (Wire_name.name earlier))
            (List.rev (List.tl (List.rev stages)))
            (List.tl stages));
    ]
