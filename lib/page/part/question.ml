open Tyxml.Html
open Platform.Ui
module D = Domain
module Entry = Platform.Ui.Entry
module W = Wire.Form.Answer

let widget : type a. a D.Form.Question.kind -> a Platform.Ui.Widget.t =
  let options os =
    List.map
      (fun o -> (o, D.Text.to_string o))
      (Platform.Proof.Lists.to_list os)
  in
  function
  | One os -> Choice (options os)
  | Many os -> Checks (options os, Fun.id)
  | Free -> Area { placeholder = "" }

let input entry user (D.Form.Question.Question q) =
  Platform.Ui.Widget.render ~name:(W.name user q.id)
    ~label:(D.Text.to_string q.prompt)
    ~encode:(fun v ->
      List.map D.Text.to_string (D.Form.Question.values q.kind v))
    (widget q.kind) entry

let inputs entry user = function
  | [ (f : _ D.Form.t) ] -> List.map (input entry user) f.questions
  | fs ->
      List.concat_map
        (fun (f : _ D.Form.t) ->
          h4 [ txt (D.Text.to_string f.title) ]
          :: List.map (input entry user) f.questions)
        fs

let show : type a. a D.Form.Question.kind -> a -> string =
 fun kind v ->
  match kind with
  | One _ -> D.Text.to_string v
  | Many _ -> String.concat ", " (List.map D.Text.to_string v)
  | Free -> Platform.Ui.Spec.optional D.Text.to_string v

let answer answers user question =
  Option.fold ~none:""
    ~some:(fun (D.Form.Answer.Answer a) -> show a.kind a.value)
    (D.Form.Answer.find user question answers)

let display questions answers user =
  List.map
    (fun (D.Form.Question.Question q) ->
      (D.Text.to_string q.prompt, answer answers user q.id))
    questions

let section questions answers : D.User.id D.User.t Platform.Ui.Section.t =
  {
    display = (fun g -> display questions answers g.id);
    prefill = (fun _ -> W.encode answers);
    inputs = (fun g ~scope:_ entry -> List.map (input entry g.id) questions);
  }
