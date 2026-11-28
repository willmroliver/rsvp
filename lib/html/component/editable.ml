open Tyxml.Html

let style = Css.editable

let frame ?title ?(controls = []) toggle content =
  div
    ~a:[ Style.cls style ]
    (Option.fold ~none:[] ~some:(fun t -> [ header [ t ] ]) title
    @ toggle
    @ (match controls with
      | [] -> []
      | cs -> [ div ~a:[ a_user_data "controls" "" ] cs ])
    @ content)

let view ?title ?controls ~id ~editing shown form =
  frame ?title ?controls
    [
      Toggle.control ~id ~checked:editing;
      Toggle.button ~id [ Icon.(view Pencil) ] [ Icon.(view Close) ];
    ]
    [ Toggle.off [ shown ]; Toggle.on [ form ] ]

let locked ?title ?controls shown =
  frame ?title ?controls [] [ Toggle.off [ shown ] ]
