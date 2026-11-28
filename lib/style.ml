type t = { name : string; css : string }

let make name css = { name; css }
let name t = t.name
let cls t = Tyxml.Html.a_class [ t.name ]
let sheet ts = String.concat "\n" (List.map (fun t -> t.css) ts)
