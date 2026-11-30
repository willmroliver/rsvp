open Tyxml.Html

let style = Css.editable

let frame ?title ?(controls = []) toggle content =
  div
    ~a:[ Css.cls style ]
    (Option.fold ~none:[] ~some:(fun t -> [ header [ t ] ]) title
    @ toggle
    @ (match controls with
      | [] -> []
      | cs -> [ div ~a:[ a_user_data "controls" "" ] cs ])
    @ content)

let view ?title ?controls ~id ~editing ~values shown form =
  let toggle = "edit-" ^ id in
  frame ?title ?controls
    [
      Toggle.control ~id:toggle ~checked:(Option.is_some editing);
      Toggle.button ~id:toggle [ Icon.(view Pencil) ] [ Icon.(view Close) ];
    ]
    [
      Toggle.off [ shown ];
      Toggle.on
        [ form (Option.value editing ~default:(Entry.of_values values)) ];
    ]

let locked ?title ?controls shown =
  frame ?title ?controls [] [ Toggle.off [ shown ] ]
