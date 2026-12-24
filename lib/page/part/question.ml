open Tyxml.Html
open Platform.Ui

let widget : type a.
    Lang.t -> Domain.Form.((Choice.id, a) Question.kind) -> a Widget.t option =
 fun l kind ->
  let choices =
    List.map
      (fun (c : _ Domain.Form.Choice.t) ->
        (c.id, Domain.Text.local l.language c.label))
      (Domain.Form.Question.choices kind)
  in
  match kind with
  | One _ -> Some (Choice choices)
  | Many _ -> Some (Checks choices)
  | Free -> Some (Area { placeholder = "" })
  | Photos -> None

let input (l : Lang.t) entry user (Domain.Form.Question.Question q) =
  Option.map
    (Widget.render ~words:l.words
       ~name:(Wire.Form.Answer.name user q.id)
       ~label:(Domain.Text.local l.language q.prompt)
       ~encode:(Wire.Form.Question.answer_codec q.kind).encode)
    (widget l q.kind)
  |> Option.map (fun render -> render entry)

let inputs (l : Lang.t) entry user = function
  | [ (f : _ Domain.Form.t) ] ->
      List.filter_map (input l entry user) f.questions
  | fs ->
      List.concat_map
        (fun (f : _ Domain.Form.t) ->
          h4 [ txt (Domain.Text.local l.language f.title) ]
          :: List.filter_map (input l entry user) f.questions)
        fs

let show : type a.
    Lang.t -> Domain.Form.((Choice.id, a) Question.kind) -> a -> string =
 fun l kind v ->
  match kind with
  | Free -> Spec.optional Domain.Text.to_string v
  | Photos -> l.albums.photos ~count:(List.length v)
  | One _ | Many _ ->
      String.concat ", "
        (List.filter_map
           (fun (c : _ Domain.Form.Choice.t) ->
             if List.mem c.id (Domain.Form.Question.chosen kind v) then
               Some (Domain.Text.local l.language c.label)
             else None)
           (Domain.Form.Question.choices kind))

let answer l answers user question =
  Option.fold ~none:""
    ~some:(fun (Domain.Form.Answer.Answer a) -> show l a.kind a.value)
    (Domain.Form.Answer.find user question answers)

let display (l : Lang.t) questions answers user =
  List.map
    (fun (Domain.Form.Question.Question q) ->
      (Domain.Text.local l.language q.prompt, answer l answers user q.id))
    questions
