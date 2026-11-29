open Platform.Ui
open Wire.Form.Question.Draft
module Kind = Wire.Form.Question.Kind

let kind (l : Lang.t) = function
  | Kind.One -> l.question.one
  | Many -> l.question.many
  | Free -> l.question.free

let label : type a. Lang.t -> a field -> string =
 fun l -> function
  | Prompt -> l.question.prompt
  | Kind -> l.question.kind
  | Options -> l.question.options

let widget : type a. Lang.t -> a field -> a Widget.t =
 fun l -> function
  | Prompt -> Input { kind = Text; placeholder = l.question.prompt_example }
  | Kind -> Choice (List.map (fun s -> (s, kind l s)) Kind.all)
  | Options -> Area { placeholder = "" }

let show : type a. Lang.t -> a field -> a -> string =
 fun l -> function
  | Prompt -> Domain.Text.to_string
  | Kind -> kind l
  | Options -> Fun.id

include Platform.Ui.Spec.Make (struct
  include Wire.Form.Question.Draft
  include Wire.Form.Question.Model

  type lang = Lang.t

  let words (l : Lang.t) = l.words
  let label = label
  let widget = widget
  let show = show
end)

let answers (l : Lang.t) n = l.question.answers ~count:n
