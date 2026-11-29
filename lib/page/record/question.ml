open Platform.Ui
open Wire.Form.Question.Draft
module Kind = Wire.Form.Question.Kind

let kind = function
  | Kind.One -> "One of several options"
  | Many -> "Any of several options"
  | Free -> "Their own words"

let label : type a. a field -> string = function
  | Prompt -> "Question"
  | Kind -> "Answer"
  | Options -> "Options, one per line"

let widget : type a. a field -> a Widget.t = function
  | Prompt ->
      Input
        {
          kind = Text;
          placeholder = "e.g. Would you like a seat on the coach?";
        }
  | Kind -> Choice (List.map (fun s -> (s, kind s)) Kind.all)
  | Options -> Area { placeholder = "" }

let show : type a. a field -> a -> string = function
  | Prompt -> Domain.Text.to_string
  | Kind -> kind
  | Options -> Fun.id

include Platform.Ui.Spec.Make (struct
  include Wire.Form.Question.Draft
  include Wire.Form.Question.Model

  let label = label
  let widget = widget
  let show = show
end)

let answers n = Platform.Ui.Spec.plural n "answer" "answers"
