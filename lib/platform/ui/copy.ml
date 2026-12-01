open Tyxml.Html

let style = Css.copy

let view ~(words : Words.t) ~id ~label value =
  div
    ~a:[ Css.cls style ]
    [
      input
        ~a:
          [
            a_input_type `Text;
            a_readonly ();
            a_value value;
            a_id id;
            a_aria "label" [ label ];
          ]
        ();
      button
        ~a:
          [
            a_button_type `Button;
            a_class [ Forms.Class.quiet ];
            a_user_data "copy-from" id;
            a_user_data "copied" words.copied;
          ]
        [ Icon.view ContentCopy; span [ txt words.copy ] ];
    ]
