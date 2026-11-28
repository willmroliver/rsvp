open Platform.Ui
open Domain.Form

let label : type a. a field -> string = function Title -> "Title"

let widget : type a. a field -> a Widget.t = function
  | Title -> Input { kind = Text; placeholder = "e.g. Dinner" }

let show : type a. a field -> a -> string = function
  | Title -> Domain.Text.to_string

include Platform.Ui.Spec.Make (struct
  include Domain.Form
  include Wire.Form.Model

  type 'k t = 'k form

  let label = label
  let widget = widget
  let show = show
end)

let questions qs =
  Platform.Ui.Spec.plural (List.length qs) "question" "questions"

let owner (event : _ Domain.Event.event option) =
  match event with
  | Some e -> Domain.Text.to_string e.title
  | None -> "Your details"

let home (event : _ Domain.Event.event option) =
  match event with
  | Some e -> Path.link Path.admin_event e.id
  | None -> Path.link Path.profile ()

let shown_on event =
  Platform.Ui.Forms.link (home event) [ Tyxml.Html.txt (owner event) ]
