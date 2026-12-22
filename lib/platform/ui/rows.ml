open Tyxml.Html
module Rows = Encoding.Rows

let style = Css.rows

let view ~(words : Words.t) ~id ~action ~key ~name ~label ~placeholder
    ?(spare = 6) entry =
  let rows =
    Result.value
      ~default:(List.map (fun v -> ("", v)) (Entry.values entry name))
      (Rows.read ~key ~value:name entry.Entry.values)
  in
  let last = List.length rows - 1 in
  let tool change icon text =
    button
      ~a:
        [
          a_button_type `Submit;
          a_name action;
          a_text_value (Rows.edit_codec.encode change);
          a_class [ Forms.Class.quiet ];
          a_aria "label" [ text ];
          a_title text;
        ]
      [ Icon.view icon ]
  in
  let row tools (k, v) =
    div
      ~a:[ a_user_data "row" "" ]
      (Forms.hidden (key, k)
      :: input
           ~a:
             [
               a_input_type `Text;
               a_name name;
               a_value v;
               a_placeholder placeholder;
               a_aria "label" [ label ];
             ]
           ()
      :: tools)
  in
  div
    ~a:[ Css.cls style ]
    [
      Field.fieldset ~legend:label ~id
        ?error:
          (Option.map
             (function
               | Encoding.Error.Missing -> words.fill_this_in
               | Duplicate | Invalid _ | Unexpected -> words.unexpected_answer)
             (Entry.reason entry name))
        (button
           ~a:
             [
               a_button_type `Submit;
               a_user_data "default" "";
               a_tabindex (-1);
               a_aria "hidden" [ "true" ];
             ]
           [ txt words.save ]
         :: List.mapi
              (fun i r ->
                row
                  ((if i > 0 then [ tool (Up i) ChevronUp words.move_up ]
                    else [])
                  @ (if i < last then
                       [ tool (Down i) ChevronDown words.move_down ]
                     else [])
                  @ [ tool (Remove i) TrashCanOutline words.remove ])
                  r)
              rows
        @ List.init spare (fun _ -> row [] ("", "")));
    ]
