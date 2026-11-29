open Harness
open Rsvp
open Domain
module G = QCheck2.Gen
module W = Wire.Rsvp
module Lists = Platform.Proof.Lists

let asked forms e = Form.asked_at e forms

let form e questions : Form.id Form.form =
  {
    id = Form.Id (Event.id_to_int e);
    owner = Event e;
    builtin = None;
    title = Option.get (Text.parse "Questions");
    questions;
  }

let answer (Question.Question q) =
  let os = List.map Text.to_string (Question.options q.kind) in
  match q.kind with
  | One _ -> G.map (fun o -> [ o ]) (G.oneof_list os)
  | Many _ ->
      G.map
        (fun keep -> List.filteri (fun i _ -> List.nth keep i) os)
        (G.list_size (G.return (List.length os)) G.bool)
  | Free -> G.oneof [ G.pure []; G.map (fun t -> [ t ]) Gen.text_string ]

let scenario =
  let open G in
  let* n = int_range 1 2 in
  let events = List.init n (fun i -> Event.Id (i + 1)) in
  let* h = Gen.invited events in
  let* targets = list_size (int_range 0 4) (oneof_list events) in
  let* questions =
    flatten_list
      (List.mapi
         (fun i e -> map (fun q -> (e, q)) (Gen.question (Question.Id (i + 1))))
         targets)
  in
  let forms =
    List.map
      (fun e ->
        form e
          (List.filter_map
             (fun (x, q) -> if x = e then Some q else None)
             questions))
      events
  in
  let+ entries =
    flatten_list
      (List.concat_map
         (fun (g : _ User.user) ->
           List.map
             (fun e ->
               let* coming = bool in
               let+ answers =
                 flatten_list
                   (List.map
                      (fun q ->
                        map
                          (List.map (fun v ->
                               (W.answer_name g.id (Question.id q), v)))
                          (answer q))
                      (asked forms e))
               in
               let answers = List.concat answers in
               (W.status_name g.id e, if coming then "coming" else "not_coming")
               :: (if coming then answers else []))
             events)
         (Lists.to_list h.users))
  in
  (h, forms, List.concat entries)

let decode (h, forms, fields) = W.decode h forms fields
let print (_, _, fields) = Show.fields fields

let coming fields =
  List.filter
    (fun (k, v) -> String.starts_with ~prefix:"status-" k && v = "coming")
    fields

let grouping =
  let open G in
  let* q = Gen.question (Question.Id 1) in
  let+ fields =
    flatten_list
      (List.init 5 (fun i ->
           map
             (List.map (fun v ->
                  (W.answer_name (User.Id (i + 1)) (Question.Id 1), v)))
             (answer q)))
  in
  (q, List.concat fields)

let decoded q fields =
  List.init 5 (fun i -> W.answer fields (User.Id (i + 1)) q)
  |> List.filter_map Result.to_option

let suite =
  suite "Wire.Rsvp"
    [
      property "a complete reply decodes, one response per member and event"
        ~print scenario (fun ((h, _, _) as s) ->
          match decode s with
          | Ok sub ->
              List.length sub.responses
              = Household.size h * List.length h.invited
          | Error _ -> false);
      property "a reply's version ignores the order it was read in" ~print
        scenario (fun input ->
          match decode input with
          | Error _ -> false
          | Ok sub ->
              let rs, xs = (sub.responses, sub.answers) in
              W.version rs xs = W.version (List.rev rs) (List.rev xs));
      property "changing a status changes the version" ~print scenario
        (fun input ->
          match decode input with
          | Error _ -> false
          | Ok sub ->
              let rs, xs = (sub.responses, sub.answers) in
              let flip (r : Rsvp.response) =
                {
                  r with
                  status = (if r.status = Coming then NotComing else Coming);
                }
              in
              W.version rs xs <> W.version (flip (List.hd rs) :: List.tl rs) xs);
      property "a reply counts only against the version it was read from" ~print
        scenario (fun ((h, f, fields) as input) ->
          match decode input with
          | Error _ -> false
          | Ok sub ->
              let current = W.version sub.responses sub.answers in
              let post token =
                W.posted h f ~current ((W.version_name, token) :: fields)
              in
              post current = Ok (Some sub) && post (current ^ "x") = Ok None);
      property "answers come only from those coming" ~print scenario
        (fun ((_, questions, fields) as s) ->
          match decode s with
          | Ok sub ->
              let expected =
                coming fields
                |> List.map (fun (k, _) ->
                    Scanf.sscanf k "status-%d-%d" (fun _ e ->
                        List.length (asked questions (Event.Id e))))
                |> List.fold_left ( + ) 0
              in
              List.length sub.answers = expected
          | Error _ -> false);
      property "every member must answer every event" ~print scenario
        (fun (h, q, fields) ->
          match
            List.find_opt
              (fun (k, _) -> String.starts_with ~prefix:"status-" k)
              fields
          with
          | Some (missing, _) ->
              Result.is_error (W.decode h q (List.remove_assoc missing fields))
          | None -> false);
      property "replies for anyone outside the household are refused" ~print
        scenario (fun (h, q, fields) ->
          Result.is_error
            (W.decode h q
               ((W.status_name (User.Id 999) (List.hd h.invited), "coming")
               :: fields)));
      property "a submission must cover exactly the invited events" ~print
        scenario (fun ((h, forms, _) as s) ->
          match decode s with
          | Error _ -> false
          | Ok sub ->
              let stray =
                { (List.hd sub.responses) with event = Event.Id 99 }
              in
              Option.is_none
                (Rsvp.submit h forms (stray :: sub.responses) sub.answers)
              && Option.is_none
                   (Rsvp.submit h forms (List.tl sub.responses) sub.answers));
      property "only people coming to an event may answer its questions" ~print
        scenario (fun ((h, forms, _) as s) ->
          match decode s with
          | Error _ -> false
          | Ok sub -> (
              let declined =
                List.map
                  (fun (r : Rsvp.response) -> { r with status = NotComing })
                  sub.responses
              in
              match sub.answers with
              | [] -> true
              | answers -> Option.is_none (Rsvp.submit h forms declined answers)
              ));
      case "a choice must be one of its options" (fun () ->
          let e = Event.Id 1 in
          let h = G.generate1 (Gen.invited [ e ]) in
          let g = (List.hd (Lists.to_list h.users) : _ User.user) in
          let os =
            Option.get (Lists.of_list [ Option.get (Text.parse "Fish") ])
          in
          let q =
            Question.with_id (Question.Id 1)
              (Question.make (Option.get (Text.parse "Main")) (One os))
          in
          let fields answer =
            List.concat_map
              (fun (m : _ User.user) ->
                ( W.status_name m.id e,
                  if m.id = g.id then "coming" else "not_coming" )
                ::
                (if m.id = g.id then
                   [ (W.answer_name m.id (Question.Id 1), answer) ]
                 else []))
              (Lists.to_list h.users)
          in
          Check.all
            [
              Check.ok (W.decode h [ form e [ q ] ] (fields "Fish"));
              Check.error (W.decode h [ form e [ q ] ] (fields "Pizza"));
            ]);
      property "by_option files every choice under exactly its options"
        ~print:(fun (_, fields) -> Show.fields fields)
        grouping
        (fun (q, fields) ->
          let answers = decoded q fields in
          let groups = Answer.by_option q answers in
          List.for_all
            (fun (o, users) ->
              List.for_all
                (fun (Answer.Answer a as answer) ->
                  List.mem a.user users = List.mem o (Answer.chosen answer))
                answers)
            groups
          && List.length (List.concat_map snd groups)
             = List.length (List.concat_map Answer.chosen answers));
      property "answers to other questions are ignored" grouping
        (fun (q, fields) ->
          let other =
            Question.with_id (Question.Id 2)
              (Question.make (Option.get (Text.parse "Other")) Free)
          in
          let noise =
            W.answer
              [ (W.answer_name (User.Id 1) (Question.Id 2), "hello") ]
              (User.Id 1) other
            |> Result.to_list
          in
          let own = decoded q fields in
          Answer.by_option q (own @ noise) = Answer.by_option q own
          && Answer.written q (own @ noise) = Answer.written q own);
      property "explore selections round-trip"
        G.(
          triple
            (oneof
               [
                 map (fun i -> Form.Scope.Event (Event.Id i)) Gen.id;
                 map (fun i -> Form.Scope.Form (Form.Id i)) Gen.id;
               ])
            (option (map (fun i -> Question.Id i) Gen.id))
            (option
               (map
                  (fun n -> Option.get (Platform.Proof.Ints.Positive.of_int n))
                  (int_range 1 20))))
        (fun (scope, question, option) ->
          let t : Wire.Answers.t = { scope; question; option } in
          Wire.Answers.decode (Wire.Answers.encode t) = Ok (Some t));
      case "an exploration takes one event or form, or selects nothing"
        (fun () ->
          let module X = Wire.Answers in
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
