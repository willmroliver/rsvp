open Tyxml.Html
open Html
open Component
module D = Domain
module Entry = Common.Entry
module W = Wire.Rsvp

let widget : type a. a D.Question.kind -> a Common.Widget.t =
  let options os =
    List.map (fun o -> (o, D.Text.to_string o)) (Proof.Lists.to_list os)
  in
  function
  | One os -> Choice (options os)
  | Many os -> Checks (options os, Fun.id)
  | Free -> Area { placeholder = "" }

let input entry guest (D.Question.Question q) =
  Common.Widget.render ~name:(W.answer_name guest q.id)
    ~label:(D.Text.to_string q.prompt)
    ~encode:(fun v -> List.map D.Text.to_string (D.Question.values q.kind v))
    (widget q.kind) entry

let inputs entry guest = function
  | [ (f : _ D.Form.form) ] -> List.map (input entry guest) f.questions
  | fs ->
      List.concat_map
        (fun (f : _ D.Form.form) ->
          h4 [ txt (D.Text.to_string f.title) ]
          :: List.map (input entry guest) f.questions)
        fs

let show : type a. a D.Question.kind -> a -> string =
 fun kind v ->
  match kind with
  | One _ -> D.Text.to_string v
  | Many _ -> String.concat ", " (List.map D.Text.to_string v)
  | Free -> Record.Spec.optional D.Text.to_string v

let answer answers guest question =
  List.find_map
    (fun (D.Answer.Answer a) ->
      if a.guest = guest && a.question = question then
        Some (show a.kind a.value)
      else None)
    answers
  |> Option.value ~default:""

let display questions answers guest =
  List.map
    (fun (D.Question.Question q) ->
      (D.Text.to_string q.prompt, answer answers guest q.id))
    questions

let of_guest answers guest =
  List.filter (fun (D.Answer.Answer a) -> a.guest = guest) answers

let section questions answers : D.Guest.id D.Guest.guest Common.Section.t =
  {
    display = (fun g -> display questions answers g.id);
    prefill = (fun g -> W.encode [] (of_guest answers g.id));
    inputs = (fun g ~scope:_ entry -> List.map (input entry g.id) questions);
  }
