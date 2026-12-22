open Tyxml.Html
open Platform.Ui
module D = Domain

let widget : type a.
    Lang.t -> (D.Form.Choice.id, a) D.Form.Question.kind -> a Widget.t option =
 fun l kind ->
  let choices =
    List.map
      (fun (c : _ D.Form.Choice.t) -> (c.id, D.Text.local l.language c.label))
      (D.Form.Question.choices kind)
  in
  match kind with
  | One _ -> Some (Choice choices)
  | Many _ -> Some (Checks choices)
  | Free -> Some (Area { placeholder = "" })
  | Photos -> None

let input (l : Lang.t) entry user (D.Form.Question.Question q) =
  Option.map
    (Widget.render ~words:l.words
       ~name:(Wire.Form.Answer.name user q.id)
       ~label:(D.Text.local l.language q.prompt)
       ~encode:(Wire.Form.Question.answer_codec q.kind).encode)
    (widget l q.kind)
  |> Option.map (fun render -> render entry)

let inputs (l : Lang.t) entry user = function
  | [ (f : _ D.Form.t) ] -> List.filter_map (input l entry user) f.questions
  | fs ->
      List.concat_map
        (fun (f : _ D.Form.t) ->
          h4 [ txt (D.Text.local l.language f.title) ]
          :: List.filter_map (input l entry user) f.questions)
        fs

let show : type a.
    Lang.t -> (D.Form.Choice.id, a) D.Form.Question.kind -> a -> string =
 fun l kind v ->
  match kind with
  | Free -> Spec.optional D.Text.to_string v
  | Photos -> l.albums.photos ~count:(List.length v)
  | One _ | Many _ ->
      String.concat ", "
        (List.filter_map
           (fun (c : _ D.Form.Choice.t) ->
             if List.mem c.id (D.Form.Question.chosen kind v) then
               Some (D.Text.local l.language c.label)
             else None)
           (D.Form.Question.choices kind))

let answer l answers user question =
  Option.fold ~none:""
    ~some:(fun (D.Form.Answer.Answer a) -> show l a.kind a.value)
    (D.Form.Answer.find user question answers)

let display (l : Lang.t) questions answers user =
  List.map
    (fun (D.Form.Question.Question q) ->
      (D.Text.local l.language q.prompt, answer l answers user q.id))
    questions
