open Tyxml.Html

let style = Css.copy

let view ~id ~label value =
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
            a_class [ "quiet" ];
            a_user_data "copy-from" id;
          ]
        [ Icon.view ContentCopy; span [ txt "Copy" ] ];
    ]
