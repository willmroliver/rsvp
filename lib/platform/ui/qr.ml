open Tyxml.Html

let style = Css.qr

let view ~(words : Words.t) ~label ~file text =
  Option.map
    (fun matrix ->
      let svg = Qrc.Matrix.to_svg matrix in
      div
        ~a:[ Css.cls style ]
        [
          div
            ~a:[ a_role [ "img" ]; a_aria "label" [ label ] ]
            [ Unsafe.data svg ];
          a
            ~a:
              [
                a_href ("data:image/svg+xml;charset=utf-8," ^ Uri.pct_encode svg);
                a_download (Some file);
                a_class [ Forms.Class.button; Forms.Class.quiet ];
              ]
            [ Icon.view Download; txt words.download ];
        ])
    (Qrc.encode text)
