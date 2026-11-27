type t = { name : string; body : string }

let make name body = { name; body }
let name t = t.name
let cls t = Tyxml.Html.a_class [ t.name ]

let sheet ts =
  String.concat "\n"
  @@ List.map (fun t -> "." ^ t.name ^ " {" ^ t.body ^ "}\n") ts
