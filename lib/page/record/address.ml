open Platform.Ui
open Domain.Address

let label : type a. a field -> string = function
  | Line1 -> "Address"
  | Line2 -> "Address line 2"
  | City -> "Town or city"
  | Country -> "Country"
  | PostCode -> "Post code"

let text = Widget.Input { kind = Text; placeholder = "" }
let line = Platform.Ui.Spec.optional Domain.Text.to_string

let widget : type a. a field -> a Widget.t = function
  | Line1 -> text
  | Line2 -> text
  | City -> text
  | Country -> text
  | PostCode -> text

let show : type a. a field -> a -> string = function
  | Line1 -> line
  | Line2 -> line
  | City -> line
  | Country -> line
  | PostCode -> line

let lines a = String.concat ", " (List.map Domain.Text.to_string (lines a))

include Platform.Ui.Spec.Make (struct
  include Domain.Address
  include Wire.Address.Model

  let label = label
  let widget = widget
  let show = show
end)

let section : complete t Section.t =
  {
    display = (fun a -> [ (label Line1, lines a) ]);
    prefill = Wire.Address.Model.encode;
    inputs = (fun _ ~scope entry -> inputs ~scope entry);
  }

let optional : complete t option Section.t =
  {
    display =
      (fun a -> [ (label Line1, Option.fold ~none:"Not given" ~some:lines a) ]);
    prefill = Wire.Address.encode_optional;
    inputs = (fun _ ~scope entry -> inputs ~scope entry);
  }
