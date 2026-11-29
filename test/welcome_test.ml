open Harness
module Lists = Rsvp.Platform.Proof.Lists
open Rsvp.Domain
module Wire_name = Rsvp.Wire.Welcome
module G = QCheck2.Gen

let form questions : Form.id Form.t =
  {
    id = Form.Id 1;
    builtin = None;
    title = Gen.english (Option.get (Text.parse "Dinner"));
    questions;
  }

let person =
  let open G in
  let* user = Gen.user in
  let* asks = bool in
  let* q = Gen.question (Form.Question.Id 1) in
  let* event = Gen.event in
  let+ response = oneof_list Event.responses in
  let user = Gen.with_id 1 user in
  let event =
    {
      event with
      id = Event.Id 1;
      forms = [ form (if asks then [ q ] else []) ];
    }
  in
  (user, [ ({ user; event; response = None } : Event.user) ], response)

let blank user (Form.Question.Question q) =
  let value : type a. (Form.Choice.id, a) Form.Question.kind -> a = function
    | One cs -> cs.head.id
    | Many _ -> []
    | Free -> None
  in
  Ok
    (Form.Answer.Answer
       { user; question = q.id; kind = q.kind; value = value q.kind })

let next response t =
  Welcome.next t
    ~respond:(fun _ -> Ok response)
    ~answer:blank ~profile:(Ok []) ~address:(Ok None)

let rec through response (t : Welcome.t) =
  t
  ::
  (match t.stage with
  | Confirm _ -> []
  | _ -> through response (Result.get_ok (next response t)))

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
      property "attending records the response given for every invitation"
        person (fun (user, events, response) ->
          let t =
            Result.get_ok
              (next response (Option.get (Welcome.start user events)))
          in
          List.for_all
            (fun (r : Event.user) -> r.response = Some response)
            t.event_users);
      property "event questions are asked exactly of someone coming to them"
        person (fun (user, events, response) ->
          let t =
            Result.get_ok
              (next response (Option.get (Welcome.start user events)))
          in
          (match t.stage with Event_forms _ -> true | _ -> false)
          = (response = Accepted
            && Form.questions (List.hd events).event.forms <> []));
      property
        "each stage is numbered one after the last, out of the same total"
        person (fun (user, events, response) ->
          let stages =
            List.map Welcome.progress
              (List.tl
                 (through response (Option.get (Welcome.start user events))))
          in
          let total = snd (List.hd stages) in
          List.for_all (fun (_, t) -> t = total) stages
          && List.map fst stages
             = List.init (List.length stages) (fun i -> i + 2)
          && fst (List.hd (List.rev stages)) = total);
      property "going back from a stage returns the stage before it" person
        (fun (user, events, response) ->
          let stages =
            through response (Option.get (Welcome.start user events))
          in
          List.for_all2
            (fun (earlier : Welcome.t) later ->
              Option.map Wire_name.name (Welcome.back later)
              = Some (Wire_name.name earlier))
            (List.rev (List.tl (List.rev stages)))
            (List.tl stages));
    ]
