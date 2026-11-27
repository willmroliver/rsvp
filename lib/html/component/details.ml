open Tyxml.Html

let style =
  Style.make "details"
    {css|
      display: grid;
      grid-template-columns: max-content 1fr;
      gap: var(--gap-sm) var(--gap-xl);
      align-items: baseline;

      & dt {
        color: var(--text-muted);
        font-size: var(--fs-xs);
        font-weight: var(--fw-strong);
        letter-spacing: var(--eyebrow);
        text-transform: uppercase;
      }

      & dd { margin: 0; }

      @media (width < 30rem) {
        grid-template-columns: 1fr;
        & dd { margin-block-end: var(--m-sm); }
      }
    |css}

let view pairs =
  dl
    ~a:[ Style.cls style ]
    (List.concat_map (fun (k, v) -> [ dt [ txt k ]; dd [ txt v ] ]) pairs)
