open Platform.Ui
open Domain.Tag

include Spec.Make (struct
  type 'k t = 'k Domain.Tag.t
  type 'a field = 'a Domain.Tag.field
  type any = Domain.Tag.any = Any : _ field -> any

  let all = all
  let get = get

  include Wire.Tag.Model

  type lang = Lang.t

  let words (l : Lang.t) = l.words

  let label : type a. Lang.t -> a field -> string =
   fun l -> function Name -> l.tags.name

  let widget : type a. Lang.t -> a field -> a Widget.t =
   fun _ -> function Name -> Input { kind = Text; placeholder = "" }

  let show : type a. Lang.t -> a field -> a -> string =
   fun _ -> function Name -> Domain.Text.to_string
end)
