open Tyxml.Html
open Platform.Ui
module D = Domain
module Entry = Platform.Ui.Entry
module W = Wire.Form.Answer

let widget : type a.
    Lang.t ->
    (D.Form.Choice.id, a) D.Form.Question.kind ->
    a Platform.Ui.Widget.t =
 fun l kind ->
  let choices =
    List.map
      (fun (c : _ D.Form.Choice.t) ->
        (c.id, D.Text.to_string (D.Localised.get l.language c.label)))
      (D.Form.Question.choices kind)
  in
  match kind with
  | One _ -> Choice choices
  | Many _ -> Checks (choices, Fun.id)
  | Free -> Area { placeholder = "" }

let input (l : Lang.t) entry user (D.Form.Question.Question q) =
  Platform.Ui.Widget.render ~words:l.words ~name:(W.name user q.id)
    ~label:(D.Text.to_string (D.Localised.get l.language q.prompt))
    ~encode:(Wire.Form.Question.answer_codec q.kind).encode (widget l q.kind)
    entry

let inputs (l : Lang.t) entry user = function
  | [ (f : _ D.Form.t) ] -> List.map (input l entry user) f.questions
  | fs ->
      List.concat_map
        (fun (f : _ D.Form.t) ->
          h4 [ txt (D.Text.to_string (D.Localised.get l.language f.title)) ]
          :: List.map (input l entry user) f.questions)
        fs

let show : type a.
    Lang.t -> (D.Form.Choice.id, a) D.Form.Question.kind -> a -> string =
 fun l kind v ->
  match kind with
  | Free -> Platform.Ui.Spec.optional D.Text.to_string v
  | _ ->
      String.concat ", "
        (List.filter_map
           (fun (c : _ D.Form.Choice.t) ->
             if List.mem c.id (D.Form.Question.chosen kind v) then
               Some (D.Text.to_string (D.Localised.get l.language c.label))
             else None)
           (D.Form.Question.choices kind))

let answer l answers user question =
  Option.fold ~none:""
    ~some:(fun (D.Form.Answer.Answer a) -> show l a.kind a.value)
    (D.Form.Answer.find user question answers)

let display (l : Lang.t) questions answers user =
  List.map
    (fun (D.Form.Question.Question q) ->
      ( D.Text.to_string (D.Localised.get l.language q.prompt),
        answer l answers user q.id ))
    questions

let section l questions answers : D.User.id D.User.t Platform.Ui.Section.t =
  {
    display = (fun g -> display l questions answers g.id);
    prefill = (fun _ -> W.encode answers);
    inputs = (fun g ~scope:_ entry -> List.map (input l entry g.id) questions);
  }
