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

  let label = label
  let widget = widget
  let show = show
end)

let questions qs =
  Platform.Ui.Spec.plural (List.length qs) "question" "questions"

let shown_on (event : _ Domain.Event.t option) =
  match event with
  | Some e ->
      Platform.Ui.Forms.link
        (Path.link Path.admin_event e.id)
        [ Tyxml.Html.txt (Domain.Text.to_string e.title) ]
  | None ->
      Platform.Ui.Forms.link
        (Path.link Path.profile ())
        [ Tyxml.Html.txt "Your details" ]
