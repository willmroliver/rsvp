open Tyxml.Html

let style = Css.editable

let header_row ?title ?(controls = []) toggle =
  match
    Option.to_list title
    @ (match controls with
      | [] -> []
      | cs -> [ div ~a:[ a_user_data "controls" "" ] cs ])
    @ toggle
  with
  | [] -> []
  | row -> [ header row ]

let frame ?title content =
  div
    ~a:
      (Css.cls style
      :: Option.fold
           ~none:[ a_user_data "untitled" "" ]
           ~some:(Fun.const []) title)
    content

let view ?title ?controls ~id ~editing ~values shown form =
  let toggle = "edit-" ^ id in
  frame ?title
    (Toggle.control ~id:toggle ~checked:(Option.is_some editing)
     :: header_row ?title ?controls
          [
            Toggle.button ~id:toggle
              [ Icon.(view Pencil) ]
              [ Icon.(view Close) ];
          ]
    @ [
        Toggle.off [ shown ];
        Toggle.on
          [ form (Option.value editing ~default:(Entry.of_values values)) ];
      ])

let locked ?title ?controls shown =
  frame ?title (header_row ?title ?controls [] @ [ shown ])
