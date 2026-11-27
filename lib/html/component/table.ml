open Tyxml.Html

let style =
  Style.make "table"
    {css|
      overflow-x: auto;
      overscroll-behavior-inline: contain;
      contain: inline-size;
      border: var(--bw) solid var(--border);
      border-radius: var(--r-lg);
      background: color-mix(in oklch, var(--surface) 70%, transparent);
      box-shadow: var(--elevation);

      & table {
        --cell-pad: var(--p-lg);
        --cell-pad-block: var(--p-md);

        inline-size: 100%;
        border-collapse: separate;
        border-spacing: 0;

        @media (width < 40rem) {
          --cell-pad: var(--p-sm);
          --cell-pad-block: var(--p-sm);
          font-size: var(--fs-sm);
        }
      }

      & :is(th, td) {
        padding: var(--cell-pad-block) var(--cell-pad);
        text-align: start;
        vertical-align: middle;
        white-space: nowrap;
      }

      & th {
        background: var(--surface-2);
        color: var(--text-muted);
        font-size: 0.8em;
        font-weight: var(--fw-strong);
        text-transform: uppercase;
      }

      & tr:not(:last-child) > td,
      & thead th {
        border-block-end: var(--bw) solid var(--border);
      }

      & tbody tr:hover {
        --row-tint: color-mix(in oklch, var(--accent) 8%, transparent);
        background: var(--row-tint);
      }

      &[data-pin-last] :is(th, td):last-child {
        position: sticky;
        inset-inline-end: 0;
        box-shadow: inset var(--bw) 0 0 var(--border);
      }

      &[data-pin-last] td:last-child {
        background: linear-gradient(var(--row-tint, transparent) 0 0), var(--surface);
      }

      & :is(button, .button) {
        min-block-size: auto;
        padding: var(--p-xs) var(--p-md);
        gap: var(--gap-xs);
        font-size: 0.8em;
      }

      & :is(button, .button):not(.accent, .success, .danger, .info) {
        background: var(--field-bg);
        color: var(--text-muted);

        &:hover {
          background: var(--surface-2);
          color: var(--text);
          box-shadow: none;
        }
      }

      & form {
        display: inline-flex;
        gap: var(--gap-xs);
      }
    |css}

let view ?(pin_last = false) ~headers ~row items =
  div
    ~a:
      (Style.cls style
      :: (if pin_last then [ a_user_data "pin-last" "" ] else []))
    [
      table
        ~thead:(thead [ tr @@ List.map (fun h -> th [ txt h ]) headers ])
        (List.map (fun item -> tr @@ List.map (fun c -> td c) (row item)) items);
    ]
