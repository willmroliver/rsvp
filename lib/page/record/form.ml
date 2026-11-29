open Platform.Ui
open Domain.Form

let label : type a. Lang.t -> a field -> string =
 fun l -> function Title -> l.form.title

let widget : type a. Lang.t -> a field -> a Widget.t =
 fun l -> function
  | Title -> Input { kind = Text; placeholder = l.form.title_example }

let show : type a. Lang.t -> a field -> a -> string =
 fun _ -> function Title -> Domain.Text.to_string

include Platform.Ui.Spec.Make (struct
  include Domain.Form
  include Wire.Form.Model

  type 'id t = Language.t * 'id Domain.Form.t
  type lang = Lang.t

  let words (l : Lang.t) = l.words
  let label = label
  let widget = widget
  let show = show
end)

let questions (l : Lang.t) qs = l.form.questions ~count:(List.length qs)

let shown_on (l : Lang.t) (event : _ Domain.Event.t option) =
  match event with
  | Some e ->
      Platform.Ui.Forms.link
        (Path.link Path.admin_event e.id)
        [
          Tyxml.Html.txt
            (Domain.Text.to_string (Domain.Localised.get l.language e.title));
        ]
  | None ->
      Platform.Ui.Forms.link
        (Path.link Path.profile ())
        [ Tyxml.Html.txt l.nav.details ]
