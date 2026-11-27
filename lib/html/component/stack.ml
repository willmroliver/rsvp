open Tyxml.Html

type dir = Row | Col
type gap = Small | Medium | Large

let style =
  Style.make "stack"
    {css|
      display: flex;
      flex-direction: column;
      gap: var(--gap-lg);

      &[data-dir="row"] {
        flex-direction: row;
        flex-wrap: wrap;
        align-items: center;
      }

      &[data-gap="sm"] { gap: var(--gap-sm); }
      &[data-gap="xl"] { gap: var(--gap-xl); }
      &[data-end] { justify-content: flex-end; }
    |css}

let view ?(dir = Col) ?(gap = Medium) ?(end_ = false) ?(a = []) content =
  div
    ~a:
      (Style.cls style
       :: a_user_data "dir" (match dir with Row -> "row" | Col -> "col")
       :: a_user_data "gap"
            (match gap with Small -> "sm" | Medium -> "md" | Large -> "xl")
       :: (if end_ then [ a_user_data "end" "" ] else [])
      @ a)
    content
