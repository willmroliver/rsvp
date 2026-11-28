open Tyxml.Html

type dir = Row | Col
type gap = Small | Medium

let style = Css.stack
let flag name on = if on then [ a_user_data name "" ] else []

let view ?(dir = Col) ?(gap = Medium) ?(end_ = false) ?(spread = false)
    ?(a = []) content =
  div
    ~a:
      (Style.cls style
       :: a_user_data "dir" (match dir with Row -> "row" | Col -> "col")
       :: a_user_data "gap" (match gap with Small -> "sm" | Medium -> "md")
       :: flag "end" end_
      @ flag "spread" spread @ a)
    content
