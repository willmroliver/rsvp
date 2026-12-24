open Harness
open Domain
module G = QCheck2.Gen
module Lists = Proof.Lists

let form e questions : Form.(id t) =
  {
    id = Form.Id.of_int (Event.Id.to_int e);
    place = Alone;
    title = Gen.english (Option.get (Text.parse "Questions"));
    questions;
  }

let answer (Form.Question.Question q) =
  let os =
    List.map
      (fun (c : _ Form.Choice.t) -> Wire.Form.Question.choice_codec.encode c.id)
      (Form.Question.choices q.kind)
  in
  match q.kind with
  | One _ -> G.map (fun o -> [ o ]) (G.oneof_list os)
  | Many _ ->
      G.map
        (fun keep -> List.filteri (fun i _ -> List.nth keep i) os)
        (G.list_size (G.return (List.length os)) G.bool)
  | Free -> G.oneof [ G.pure []; G.map (fun t -> [ t ]) Gen.text_string ]
  | Photos -> G.pure []

let ids (h : Household.t) =
  List.map (fun (u : User.t) -> u.id) (Lists.to_list h.users)

let invite h events =
  List.concat_map
    (fun (event : _ Event.t) ->
      List.map
        (fun user -> ({ user; event; response = None } : Event.user))
        (Lists.to_list h.Household.users))
    events

let scenario =
  let open G in
  let* n = int_range 1 2 in
  let* h = Gen.household in
  let* base = Gen.event in
  let* questions =
    flatten_list
      (List.init n (fun i ->
           let* asks = bool in
           if asks then
             map
               (fun q -> [ q ])
               (Gen.question (Form.Question.Id.of_int (i + 1)))
           else pure []))
  in
  let events =
    List.mapi
      (fun i qs ->
        let id = Event.Id.of_int (i + 1) in
        { base with id; forms = [ form id qs ] })
      questions
  in
  let events = invite h events in
  let+ entries =
    flatten_list
      (List.map
         (fun ((e : _ Event.t), u) ->
           let* coming = bool in
           let+ answers =
             flatten_list
               (List.map
                  (fun q ->
                    map
                      (List.map (fun v ->
                           (Wire.Form.Answer.name u (Form.Question.id q), v)))
                      (answer q))
                  (Form.questions e.forms))
           in
           ( Wire.Event.response_name u e.id,
             if coming then "accepted" else "declined" )
           :: (if coming then List.concat answers else []))
         (List.map (fun (r : Event.user) -> (r.event, r.user.id)) events))
  in
  (h, events, List.concat entries)

let decode (_, events, fields) = Wire.Event.responses events fields
let print (_, _, fields) = Show.fields fields

let accepted fields =
  List.filter
    (fun (k, v) -> String.starts_with ~prefix:"response-" k && v = "accepted")
    fields

let grouping =
  let open G in
  let* q = Gen.question (Form.Question.Id.of_int 1) in
  let+ fields =
    flatten_list
      (List.init 5 (fun i ->
           map
             (List.map (fun v ->
                  ( Wire.Form.Answer.name
                      (User.Id.of_int (i + 1))
                      (Form.Question.Id.of_int 1),
                    v )))
             (answer q)))
  in
  (q, List.concat fields)

let audience =
  List.init 5 (fun i -> Gen.with_id (i + 1) (G.generate1 Gen.profile))

let decoded q fields =
  List.init 5 (fun i ->
      Wire.Form.Answer.decode fields (User.Id.of_int (i + 1)) q)
  |> List.filter_map Result.to_option

let suite =
  suite "Wire.Event"
    [
      property "a complete reply decodes, one reply per person and event" ~print
        scenario (fun ((h, events, _) as s) ->
          match decode s with
          | Ok (replies, _) -> List.length replies = List.length events
          | Error _ -> false);
      property "a reply's version ignores the order it was read in" ~print
        scenario (fun (_, events, _) ->
          Wire.Event.version events [] = Wire.Event.version (List.rev events) []);
      property "changing a reply changes the version" ~print scenario
        (fun (_, events, _) ->
          let flip = function
            | Some Event.Accepted -> Some Event.Declined
            | Some Declined | None -> Some Accepted
          in
          match events with
          | (r : Event.user) :: others ->
              Wire.Event.version events []
              <> Wire.Event.version
                   ({ r with response = flip r.response } :: others)
                   []
          | _ -> true);
      property "a reply counts only against the version it was read from" ~print
        scenario (fun ((_, events, fields) as input) ->
          match decode input with
          | Error _ -> false
          | Ok sub ->
              let current = Wire.Event.version events [] in
              let post token =
                Wire.Event.posted events ~current
                  ((Wire.Event.version_name, token) :: fields)
              in
              post current = Ok (Some sub) && post (current ^ "x") = Ok None);
      property "answers come only from those coming" ~print scenario
        (fun ((_, events, fields) as s) ->
          match decode s with
          | Ok (_, answers) ->
              let expected =
                accepted fields
                |> List.map (fun (k, _) ->
                    Scanf.sscanf k "response-%d-%d" (fun u e ->
                        List.concat_map
                          (fun (r : Event.user) ->
                            if
                              r.event.id = Event.Id.of_int e
                              && r.user.id = User.Id.of_int u
                            then Form.questions r.event.forms
                            else [])
                          events
                        |> List.length))
                |> List.fold_left ( + ) 0
              in
              List.length answers = expected
          | Error _ -> false);
      property "everyone invited must reply to every event" ~print scenario
        (fun (_, events, fields) ->
          match
            List.find_opt
              (fun (k, _) -> String.starts_with ~prefix:"response-" k)
              fields
          with
          | Some (missing, _) ->
              Result.is_error
                (Wire.Event.responses events (List.remove_assoc missing fields))
          | None -> false);
      property "replies for anyone not invited are refused" ~print scenario
        (fun (_, events, fields) ->
          Result.is_error
            (Wire.Event.responses events
               (( Wire.Event.response_name (User.Id.of_int 999)
                    (Event.Id.of_int 1),
                  "accepted" )
               :: fields)));
      case "a choice must be one of its options" (fun () ->
          let e = Event.Id.of_int 1 in
          let h = G.generate1 Gen.household in
          let g = (List.hd (Lists.to_list h.users) : User.t) in
          let q =
            Form.Question.with_id
              (Form.Question.Id.of_int 1)
              (Form.Question.make
                 (Gen.english (Option.get (Text.parse "Main")))
                 (One
                    (Gen.choices
                       (fun n -> Form.Choice.Id.of_int (n + 1))
                       [ Option.get (Text.parse "Fish") ])))
          in
          let fields answer =
            List.concat_map
              (fun (m : User.t) ->
                ( Wire.Event.response_name m.id e,
                  if m.id = g.id then "accepted" else "declined" )
                ::
                (if m.id = g.id then
                   [
                     ( Wire.Form.Answer.name m.id (Form.Question.Id.of_int 1),
                       answer );
                   ]
                 else []))
              (Lists.to_list h.users)
          in
          let events =
            invite h
              [
                {
                  (G.generate1 Gen.event) with
                  id = e;
                  forms = [ form e [ q ] ];
                };
              ]
          in
          Check.all
            [
              Check.ok (Wire.Event.responses events (fields "1"));
              Check.error (Wire.Event.responses events (fields "2"));
            ]);
      property "by_choice files every answer under exactly its choices"
        ~print:(fun (_, fields) -> Show.fields fields)
        grouping
        (fun (q, fields) ->
          let answers = decoded q fields in
          let groups = Form.Answer.by_choice q audience answers in
          List.for_all
            (fun ((c : _ Form.Choice.t), users) ->
              List.for_all
                (fun (Form.Answer.Answer a as answer) ->
                  List.exists (fun (u : User.t) -> u.id = a.user) users
                  = List.mem c.id (Form.Answer.chosen answer))
                answers)
            groups
          && List.length (List.concat_map snd groups)
             = List.length (List.concat_map Form.Answer.chosen answers));
      property "answers to other questions are ignored" grouping
        (fun (q, fields) ->
          let other =
            Form.Question.with_id
              (Form.Question.Id.of_int 2)
              (Form.Question.make
                 (Gen.english (Option.get (Text.parse "Other")))
                 Free)
          in
          let noise =
            Wire.Form.Answer.decode
              [
                ( Wire.Form.Answer.name (User.Id.of_int 1)
                    (Form.Question.Id.of_int 2),
                  "hello" );
              ]
              (User.Id.of_int 1) other
            |> Result.to_list
          in
          let own = decoded q fields in
          Form.Answer.by_choice q audience (own @ noise)
          = Form.Answer.by_choice q audience own
          && Form.Answer.written q audience (own @ noise)
             = Form.Answer.written q audience own);
      property "only the audience is counted" grouping (fun (q, fields) ->
          let answers = decoded q fields in
          List.for_all
            (fun (_, users) -> users = [])
            (Form.Answer.by_choice q [] answers)
          && Form.Answer.written q [] answers = []);
      property "explore selections round-trip"
        G.(
          triple
            (oneof
               [
                 map (fun i -> Event.Scope.Event (Event.Id.of_int i)) Gen.id;
                 map (fun i -> Event.Scope.Form (Form.Id.of_int i)) Gen.id;
               ])
            (option (map Form.Question.Id.of_int Gen.id))
            (option
               (map
                  (fun n -> Option.get (Proof.Ints.Positive.of_int n))
                  (int_range 1 20))))
        (fun (scope, question, option) ->
          let t : Wire.Selection.t = { scope; question; option } in
          Wire.Selection.decode (Wire.Selection.encode t) = Ok (Some t));
      case "an exploration takes one event or form, or selects nothing"
        (fun () ->
          let module X = Wire.Selection in
          Check.all
            [
              Check.equal ~expected:(Ok None) (X.decode []);
              Check.error (X.decode [ (X.Name.event, "1"); (X.Name.form, "1") ]);
              Check.error
                (X.decode [ (X.Name.event, "1"); (X.Name.option, "0") ]);
              Check.error
                (X.decode [ (X.Name.event, "1"); (X.Name.option, "-1") ]);
            ]);
    ]

let rows =
  let open G in
  let* today = Gen.datetime in
  let+ events =
    list_size (int_range 0 5)
      (pair Gen.event (option (oneof_list Event.responses)))
  in
  ( today.date,
    List.mapi
      (fun i ((e : Event.(draft t)), response) : Event.user ->
        {
          user = List.hd audience;
          event = { e with id = Event.Id.of_int (i + 1) };
          response;
        })
      events )

let domain =
  Harness.suite "Domain.Event"
    [
      property "a countdown is to the soonest event ahead not declined" rows
        (fun (today, rows) ->
          let coming =
            List.filter_map
              (fun (r : Event.user) ->
                match r.response with
                | Some Declined -> None
                | Some Accepted | None ->
                    Some (Calendar.days today r.event.schedule.from.date))
              rows
          in
          match Event.countdown ~today rows with
          | Some days ->
              days >= 0 && List.mem days coming
              && List.for_all (fun d -> d < 0 || d >= days) coming
          | None -> List.for_all (fun d -> d < 0) coming);
    ]
