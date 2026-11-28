open Tyxml.Html

type tone = Success | Warning

let style = Css.notice

let view tone text =
  let name, role, icon =
    match tone with
    | Success -> ("success", "status", Icon.Check)
    | Warning -> ("warning", "alert", Icon.AlertCircleOutline)
  in
  div
    ~a:[ Style.cls style; a_user_data "tone" name; a_role [ role ] ]
    [ Icon.view icon; txt text ]
