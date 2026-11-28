open Tyxml.Html

let style = Css.details

let rich pairs =
  dl
    ~a:[ Style.cls style ]
    (List.concat_map (fun (k, v) -> [ dt [ txt k ]; dd v ]) pairs)

let view pairs = rich (List.map (fun (k, v) -> (k, [ txt v ])) pairs)
