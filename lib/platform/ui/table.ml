open Tyxml.Html

let style = Css.table

let view ?(wrap = false) ~empty ~headers ~row items =
  let rows =
    match items with
    | [] -> [ tr [ td ~a:[ a_colspan (List.length headers) ] [ txt empty ] ] ]
    | items ->
        List.map (fun item -> tr @@ List.map (fun c -> td c) (row item)) items
  in
  div
    ~a:(Css.cls style :: (if wrap then [ a_user_data "wrap" "" ] else []))
    [
      table
        ~thead:(thead [ tr @@ List.map (fun h -> th [ txt h ]) headers ])
        rows;
    ]
