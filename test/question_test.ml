open Harness
module Lists = Rsvp.Platform.Proof.Lists
open Rsvp.Domain
module G = QCheck2.Gen

let text s = Option.get (Text.parse s)
let builtins = Result.get_ok Rsvp.Core.Builtin.Profile.questions
let english = Rsvp.Language.En_gb

let value : type a. (Form.Choice.id, a) Form.Question.kind -> a G.t =
 fun kind ->
  let open G in
  let ids cs =
    List.map (fun (c : _ Form.Choice.t) -> c.id) (Lists.to_list cs)
  in
  match kind with
  | One cs -> oneof_list (ids cs)
  | Many cs ->
      map
        (fun keep -> List.filteri (fun i _ -> List.nth keep i) (ids cs))
        (list_size (pure (Lists.length cs)) bool)
  | Free -> option Gen.text

let answered =
  let open G in
  let* (Form.Question.Question q as question) =
    Gen.question (Form.Question.Id 1)
  in
  let+ value = value q.kind in
  ( question,
    Form.Answer.Answer
      {
        user = User.Id 1;
        question = Form.Question.id question;
        kind = q.kind;
        value;
      } )

let edit (Form.Question.Question q as question) kind =
  Form.Question.update english question (Form.Question.make q.prompt kind)

let draft cs = Lists.map (fun (c : _ Form.Choice.t) -> { c with id = () }) cs

let unchanged (Form.Question.Question q as question) =
  match q.kind with
  | One cs -> edit question (One (draft cs))
  | Many cs -> edit question (Many (draft cs))
  | Free -> edit question Free

let without_first (Form.Question.Question q as question) =
  match Form.Question.choices q.kind with
  | [] -> None
  | first :: rest -> (
      match (Lists.of_list rest, q.kind) with
      | Some rest, One _ -> Some (first, edit question (One (draft rest)))
      | Some rest, Many _ -> Some (first, edit question (Many (draft rest)))
      | _ -> None)

let lines =
  let open G in
  let* (Form.Question.Question q as question) =
    Gen.question (Form.Question.Id 1)
  in
  let* kept =
    flatten_list
      (List.map
         (fun (c : _ Form.Choice.t) ->
           map
             (fun keep ->
               if keep then [ Localised.get english c.label ] else [])
             bool)
         (Form.Question.choices q.kind))
  in
  let+ added = list_size (int_range 0 3) Gen.text in
  (question, List.concat kept @ added)

let form =
  let open G in
  let* n = int_range 1 6 in
  let* questions =
    flatten_list
      (List.init n (fun i -> Gen.question (Form.Question.Id (i + 1))))
  in
  let+ pick = int_range 1 n and+ direction = oneof_list Form.[ Up; Down ] in
  ( ({
       id = Form.Id 1;
       builtin = None;
       title = Gen.english (text "Form");
       questions;
     }
      : Form.id Form.t),
    Form.Question.Id pick,
    direction )

let suite =
  suite "Domain.Form.Question"
    [
      case "built-in questions keep their names" (fun () ->
          Check.equal ~pp:(Show.list Fun.id)
            ~expected:[ "diet"; "allergies"; "notes" ]
            (List.filter_map Form.Question.builtin builtins));
      case "built-in choices have stable keys" (fun () ->
          Check.equal ~pp:(Show.list Fun.id)
            ~expected:[ "none"; "pescatarian"; "vegetarian"; "vegan" ]
            (match builtins with
            | Form.Question.Question q :: _ ->
                List.filter_map
                  (fun (c : _ Form.Choice.t) -> c.key)
                  (Form.Question.choices q.kind)
            | [] -> []));
      property "editing keeps the question's identity"
        (Gen.question (Form.Question.Id 1)) (fun question ->
          Form.Question.id (edit question Free) = Form.Question.id question);
      property "an answer's wire form reads back unchanged" answered
        (fun (_, Form.Answer.Answer a) ->
          let codec = Rsvp.Wire.Form.Question.answer_codec a.kind in
          codec.decode (codec.encode a.value) = Ok a.value);
      property
        "an edit keeps the choice of every unchanged line, and only those" lines
        (fun ((Form.Question.Question q as question), lines) ->
          match
            Rsvp.Wire.Form.Question.decode english
              Rsvp.Wire.Form.Question.Name.
                [
                  (prompt, "Edited");
                  ( kind,
                    Rsvp.Wire.Form.Question.(
                      Kind.codec.encode (Kind.tag q.kind)) );
                  (options, String.concat "\n" (List.map Text.to_string lines));
                ]
          with
          | Error _ -> lines = [] || Form.Question.choices q.kind = []
          | Ok draft ->
              let (Form.Question.Question edited) =
                Form.Question.update english question draft
              in
              let label (c : _ Form.Choice.t) = Localised.get english c.label in
              List.for_all
                (fun (c : _ Form.Choice.t) ->
                  c.id
                  = Option.map
                      (fun (o : _ Form.Choice.t) -> o.id)
                      (List.find_opt
                         (fun o -> label o = label c)
                         (Form.Question.choices q.kind)))
                (Form.Question.choices edited.kind));
      property "an answer carries over an unchanged edit" answered
        (fun (question, answer) ->
          Form.Answer.carry answer (unchanged question) = Some answer);
      property "a single choice carries over to a multiple choice" answered
        (fun ((Form.Question.Question q as question), answer) ->
          match q.kind with
          | One cs ->
              Option.is_some
                (Form.Answer.carry answer (edit question (Many (draft cs))))
          | _ -> true);
      property "removing an option drops exactly the answers that chose it"
        answered (fun (question, (Form.Answer.Answer a as answer)) ->
          match without_first question with
          | None -> true
          | Some (first, revised) ->
              Option.is_none (Form.Answer.carry answer revised)
              = List.mem first.id (Form.Question.chosen a.kind a.value));
      property "moving a question keeps the same questions" form
        (fun (f, id, direction) ->
          let moved = Form.move id direction f in
          List.sort compare (List.map Form.Question.id moved.questions)
          = List.sort compare (List.map Form.Question.id f.questions));
      property "moving down then up restores the order, unless already last"
        form (fun (f, id, _) ->
          let ids (t : _ Form.t) = List.map Form.Question.id t.questions in
          let last = List.rev (ids f) |> List.hd in
          id = last || ids (Form.move id Up (Form.move id Down f)) = ids f);
      property "the first question cannot move up, nor the last down" form
        (fun (f, _, _) ->
          let ids (t : _ Form.t) = List.map Form.Question.id t.questions in
          let first = List.hd (ids f) and last = List.hd (List.rev (ids f)) in
          ids (Form.move first Up f) = ids f
          && ids (Form.move last Down f) = ids f);
      property "a lossy edit is refused unless confirmed, and saves otherwise"
        answered (fun (question, answer) ->
          match without_first question with
          | None -> true
          | Some (_, revised) -> (
              let lost =
                match Form.Answer.migrate [ answer ] revised with _, l -> l
              in
              match
                ( Form.Answer.revise [ answer ] revised ~confirmed:false,
                  Form.Answer.revise [ answer ] revised ~confirmed:true )
              with
              | Lossy l, Save d -> lost <> [] && l = lost && d = lost
              | Save [], Save [] -> lost = []
              | _ -> false));
    ]
