open Platform.Ui

include Spec.Make (struct
  include Domain.Form
  include Wire.Form.Model

  type 'id t = Language.t * 'id Domain.Form.t
  type lang = Lang.t

  let words (l : Lang.t) = l.words

  let label : type a. Lang.t -> a field -> string =
   fun l -> function Title -> l.form.title

  let widget : type a. Lang.t -> a field -> a Widget.t =
   fun l -> function
    | Title -> Input { kind = Text; placeholder = l.form.title_example }

  let show : type a. Lang.t -> a field -> a -> string =
   fun _ -> function Title -> Domain.Text.to_string
end)

let questions (l : Lang.t) qs = l.form.questions ~count:(List.length qs)

let shown_on (l : Lang.t) (event : _ Domain.Event.t option)
    (f : _ Domain.Form.t) =
  match (event, f.place) with
  | Some e, _ ->
      Forms.link
        (Path.link Path.admin_event e.id)
        [ Tyxml.Html.txt (Domain.Text.local l.language e.title) ]
  | None, Builtin _ ->
      Forms.link
        (Path.link Path.profile ())
        [ Tyxml.Html.txt l.nav.your_details ]
  | None, (Event _ | Alone) ->
      Forms.link
        (Path.link Path.answers f.id)
        [ Tyxml.Html.txt l.forms.own_page ]
