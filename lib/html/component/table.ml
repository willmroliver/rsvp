open Tyxml.Html

let style = Css.table

let view ?(empty = "Nothing here yet") ~headers ~row items =
  let rows =
    match items with
    | [] -> [ tr [ td ~a:[ a_colspan (List.length headers) ] [ txt empty ] ] ]
    | items ->
        List.map (fun item -> tr @@ List.map (fun c -> td c) (row item)) items
  in
  div
    ~a:[ Style.cls style ]
    [
      table
        ~thead:(thead [ tr @@ List.map (fun h -> th [ txt h ]) headers ])
        rows;
    ]
