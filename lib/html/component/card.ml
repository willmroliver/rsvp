open Tyxml.Html

let style =
  Style.make "card"
    {css|
      padding: var(--p-2xl);
      border: var(--bw) solid var(--border);
      border-radius: var(--r-lg);
      background: color-mix(in oklch, var(--surface) 70%, transparent);
      box-shadow: var(--elevation);

      &[data-glass] {
        background: color-mix(in oklch, var(--surface) 20%, transparent);
        backdrop-filter: blur(8px);
      }
    |css}

let view ?(glass = false) ?(a = []) content =
  div
    ~a:
      ((Style.cls style :: (if glass then [ a_user_data "glass" "" ] else []))
      @ a)
    content
