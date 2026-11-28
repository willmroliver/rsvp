open Harness
module Lists = Rsvp.Platform.Proof.Lists
open Rsvp.Domain
module G = QCheck2.Gen

let text s = Option.get (Text.parse s)
let builtins = Result.get_ok Profile.questions

let chosen : type a. a Question.kind -> Text.t list G.t =
 fun kind ->
  let open G in
  match kind with
  | One os -> map (fun o -> [ o ]) (oneof_list (Lists.to_list os))
  | Many os ->
      let os = Lists.to_list os in
      map
        (fun keep -> List.filteri (fun i _ -> List.nth keep i) os)
        (list_size (pure (List.length os)) bool)
  | Free -> oneof [ pure []; map (fun t -> [ t ]) Gen.text ]

let answered =
  let open G in
  let* (Question.Question q as question) =
    G.map (Question.with_id (Question.Id 1)) Gen.draft_question
  in
  let+ values = chosen q.kind in
  match Question.accept q.kind values with
  | Ok value ->
      ( question,
        Answer.Answer
          {
            user = User.Id 1;
            question = Question.id question;
            kind = q.kind;
            value;
          } )
  | Error _ -> failwith "generated an unacceptable answer"

let without_first (Question.Question q as question) =
  match Question.options q.kind with
  | [] -> None
  | first :: rest -> (
      let rest = List.filter (fun o -> o <> first) rest in
      match (Lists.of_list rest, q.kind) with
      | Some rest, One _ ->
          Some (first, Question.revise question q.prompt (One rest))
      | Some rest, Many _ ->
          Some (first, Question.revise question q.prompt (Many rest))
      | _ -> None)

let form =
  let open G in
  let* n = int_range 1 6 in
  let* questions =
    flatten_list (List.init n (fun i -> Gen.question (Question.Id (i + 1))))
  in
  let+ pick = int_range 1 n and+ direction = oneof_list Form.[ Up; Down ] in
  ( ({
       id = Form.Id 1;
       owner = Profile;
       builtin = None;
       title = text "Form";
       questions;
     }
      : Form.id Form.form),
    Question.Id pick,
    direction )

let suite =
  suite "Domain.Question"
    [
      case "built-in questions keep their names" (fun () ->
          Check.equal ~pp:(Show.list Fun.id)
            ~expected:[ "diet"; "allergies"; "notes" ]
            (List.filter_map Question.builtin builtins));
      property "revising keeps the question's identity" Gen.draft_question
        (fun (Question.Question q as question) ->
          let revised = Question.revise question q.prompt Free in
          Question.id revised = Question.id question);
      property "accepted values read back unchanged" answered
        (fun (_, Answer.Answer a) ->
          Question.accept a.kind (Question.values a.kind a.value) = Ok a.value);
      property "an answer carries over to its own question" answered
        (fun (question, answer) -> Answer.carry answer question = Some answer);
      property "a single choice carries over to a multiple choice" answered
        (fun ((Question.Question q as question), answer) ->
          match q.kind with
          | One os ->
              Option.is_some
                (Answer.carry answer
                   (Question.revise question q.prompt (Many os)))
          | _ -> true);
      property "removing an option drops exactly the answers that chose it"
        answered (fun (question, (Answer.Answer a as answer)) ->
          match without_first question with
          | None -> true
          | Some (first, revised) ->
              Option.is_none (Answer.carry answer revised)
              = List.mem first (Question.values a.kind a.value));
      property "moving a question keeps the same questions" form
        (fun (f, id, direction) ->
          let moved = Form.move id direction f in
          List.sort compare (List.map Question.id moved.questions)
          = List.sort compare (List.map Question.id f.questions));
      property "moving down then up restores the order, unless already last"
        form (fun (f, id, _) ->
          let ids (t : _ Form.form) = List.map Question.id t.questions in
          let last = List.rev (ids f) |> List.hd in
          id = last || ids (Form.move id Up (Form.move id Down f)) = ids f);
      property "the first question cannot move up, nor the last down" form
        (fun (f, _, _) ->
          let ids (t : _ Form.form) = List.map Question.id t.questions in
          let first = List.hd (ids f) and last = List.hd (List.rev (ids f)) in
          ids (Form.move first Up f) = ids f
          && ids (Form.move last Down f) = ids f);
      property "a lossy edit is refused unless confirmed, and saves otherwise"
        answered (fun (question, answer) ->
          match without_first question with
          | None -> true
          | Some (_, revised) -> (
              let lost =
                match Answer.migrate [ answer ] revised with _, l -> l
              in
              match
                ( Answer.revise [ answer ] revised ~confirmed:false,
                  Answer.revise [ answer ] revised ~confirmed:true )
              with
              | Lossy l, Save d -> lost <> [] && l = lost && d = lost
              | Save [], Save [] -> lost = []
              | _ -> false));
    ]
