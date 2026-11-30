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

let view ?title ?controls ~id ~editing ~values shown form =
  let toggle = "edit-" ^ id in
  div
    ~a:[ Css.cls style ]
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
  div ~a:[ Css.cls style ] (header_row ?title ?controls [] @ [ shown ])
