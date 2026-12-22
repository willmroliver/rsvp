type delivery = Direct | Transformed

let deliveries = [ Direct; Transformed ]

let delivery =
  Encoding.Codec.enum ~all:deliveries (function
    | Direct -> "direct"
    | Transformed -> "transformed")

let options ?(format = "auto") = function
  | Some edge ->
      Printf.sprintf "width=%d,height=%d,fit=scale-down,format=%s" edge edge
        format
  | None -> "format=" ^ format

let path ?format delivery edge route =
  match delivery with
  | Direct -> route
  | Transformed ->
      Http.Route.under [ "cdn-cgi"; "image"; options ?format edge ] route
