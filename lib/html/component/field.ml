open Tyxml.Html

let style =
  Style.make "field"
    {css|
      display: grid;
      gap: var(--gap-xs);
      align-content: start;

      & [data-error] {
        color: var(--danger);
        font-size: var(--fs-sm);
      }

      &:has([data-error]) :is(input, select, textarea, label:has(> input)) {
        --rim: linear-gradient(var(--danger) 0 0);
      }
    |css}

let error = function
  | Some msg -> [ small ~a:[ a_user_data "error" "" ] [ txt msg ] ]
  | None -> []

let labelled ~label:text ~id ?error:msg control =
  div
    ~a:[ Style.cls style ]
    ([ label ~a:[ a_label_for id ] [ txt text ]; control ] @ error msg)

let fieldset ~legend:text ?error:msg controls =
  div
    ~a:[ Style.cls style ]
    ([ fieldset ~legend:(legend [ txt text ]) controls ] @ error msg)
