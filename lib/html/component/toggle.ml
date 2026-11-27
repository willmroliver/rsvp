open Tyxml.Html

let style =
  Style.make "toggle"
    {css|
      &:not(:has([data-toggle="ctrl"]:checked)) [data-toggle="on"],
      &:has([data-toggle="ctrl"]:checked) [data-toggle="off"] {
        display: none !important;
      }
    |css}

let view ?(a = []) content = div ~a:(Style.cls style :: a) content

let control ?(checked = false) ?(a = []) () =
  input
    ~a:
      ([ a_input_type `Checkbox; a_user_data "toggle" "ctrl" ]
      @ (if checked then [ a_checked () ] else [])
      @ a)
    ()

let on content = div ~a:[ a_user_data "toggle" "on" ] content
let off content = div ~a:[ a_user_data "toggle" "off" ] content

let button ~checked ~off:off_content ~on:on_content =
  label
    ~a:[ a_class [ "button" ] ]
    [
      control ~checked ~a:[ a_hidden `Hidden ] ();
      span ~a:[ a_user_data "toggle" "off" ] off_content;
      span ~a:[ a_user_data "toggle" "on" ] on_content;
    ]
