open Tyxml.Html

let style = Css.toggle

let control ~id ~checked =
  input
    ~a:
      ([ a_input_type `Checkbox; Css.cls style; a_id id; a_hidden `Hidden ]
      @ if checked then [ a_checked () ] else [])
    ()

let button ?(classes = []) ~id off on =
  label
    ~a:[ a_label_for id; a_class (Forms.Class.button :: classes) ]
    [
      span ~a:[ a_user_data "toggle" "off" ] off;
      span ~a:[ a_user_data "toggle" "on" ] on;
    ]

let on content = div ~a:[ a_user_data "toggle" "on" ] content
let off content = div ~a:[ a_user_data "toggle" "off" ] content
