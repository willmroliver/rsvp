open Platform.Ui
open Domain.Address

let label : type a. Lang.t -> a field -> string =
 fun l -> function
  | Line1 -> l.address.line1
  | Line2 -> l.address.line2
  | City -> l.address.city
  | Country -> l.address.country
  | PostCode -> l.address.post_code

let text = Widget.Input { kind = Text; placeholder = "" }
let line = Platform.Ui.Spec.optional Domain.Text.to_string

let widget : type a. Lang.t -> a field -> a Widget.t =
 fun _ -> function
  | Line1 -> text
  | Line2 -> text
  | City -> text
  | Country -> text
  | PostCode -> text

let show : type a. Lang.t -> a field -> a -> string =
 fun _ -> function
  | Line1 -> line
  | Line2 -> line
  | City -> line
  | Country -> line
  | PostCode -> line

let lines a = String.concat ", " (List.map Domain.Text.to_string (lines a))

include Platform.Ui.Spec.Make (struct
  include Domain.Address
  include Wire.Address.Model

  type lang = Lang.t

  let words (l : Lang.t) = l.words
  let label = label
  let widget = widget
  let show = show
end)

let section l : complete t Section.t =
  {
    display = (fun a -> [ (label l Line1, lines a) ]);
    prefill = Wire.Address.Model.encode;
    inputs = (fun _ ~scope entry -> inputs l ~scope entry);
  }

let optional (l : Lang.t) : complete t option Section.t =
  {
    display =
      (fun a ->
        [ (label l Line1, Option.fold ~none:l.address.none ~some:lines a) ]);
    prefill = Wire.Address.encode_optional;
    inputs = (fun _ ~scope entry -> inputs l ~scope entry);
  }
