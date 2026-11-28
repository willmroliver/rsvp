open Tyxml.Html

let style = Css.field
let error_id id = id ^ "-error"

let error id = function
  | Some msg ->
      [ small ~a:[ a_id (error_id id); a_user_data "error" "" ] [ txt msg ] ]
  | None -> []

let described id = function
  | Some _ ->
      [ a_aria "invalid" [ "true" ]; a_aria "describedby" [ error_id id ] ]
  | None -> []

let labelled ~label:text ~id ?error:msg control =
  div
    ~a:[ Style.cls style ]
    ([ label ~a:[ a_label_for id ] [ txt text ]; control ] @ error id msg)

let fieldset ~legend:text ~id ?error:msg controls =
  div
    ~a:[ Style.cls style ]
    (fieldset ~a:(described id msg) ~legend:(legend [ txt text ]) controls
    :: error id msg)
