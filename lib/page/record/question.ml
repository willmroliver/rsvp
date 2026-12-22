open Platform.Ui
module Kind = Wire.Form.Question.Kind

let kind (l : Lang.t) = function
  | Kind.One -> l.question.one_of_several
  | Many -> l.question.any_of_several
  | Free -> l.question.their_own_words
  | Photos -> l.question.photos

include Spec.Make (struct
  include Wire.Form.Question.Draft
  include Wire.Form.Question.Model

  type lang = Lang.t

  let words (l : Lang.t) = l.words

  let label : type a. Lang.t -> a field -> string =
   fun l -> function Prompt -> l.question.prompt | Kind -> l.question.kind

  let widget : type a. Lang.t -> a field -> a Widget.t =
   fun l -> function
    | Prompt -> Input { kind = Text; placeholder = l.question.prompt_example }
    | Kind -> Segments (List.map (fun s -> (s, kind l s)) Kind.all)

  let show : type a. Lang.t -> a field -> a -> string =
   fun l -> function Prompt -> Domain.Text.to_string | Kind -> kind l
end)

let inputs (l : Lang.t) ~(place : Domain.Form.place) ?scope entry =
  [
    input l ?scope entry Prompt;
    Widget.render ~words:l.words ?scope ~name:Wire.Form.Question.Name.kind
      ~label:l.question.kind
      ~encode:(fun k -> [ Kind.codec.encode k ])
      (Segments
         (List.map
            (fun s -> (s, kind l s))
            (match place with
            | Alone -> Kind.all
            | Builtin _ | Event _ -> [ One; Many; Free ])))
      entry;
  ]

let options (l : Lang.t) ~scope entry =
  let name = Wire.Form.Question.Name.options in
  Rows.view ~words:l.words
    ~id:(Forms.field_id (scope ^ "-" ^ name))
    ~action:Wire.Form.Question.Name.row ~key:Wire.Form.Question.Name.choice
    ~name ~label:l.question.options ~placeholder:l.question.option_example entry

let answers (l : Lang.t) n = l.question.answers ~count:n
