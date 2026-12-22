module Error = Encoding.Error

type t = { values : (string * string) list; errors : Error.errors option }

let blank = { values = []; errors = None }
let of_values values = { values; errors = None }
let invalid values errors = { values; errors = Some errors }
let values entry name = Encoding.Decode.values entry.values name
let value entry name = match values entry name with v :: _ -> v | [] -> ""

let reason entry name =
  Option.bind entry.errors (fun es -> Error.for_field es name)

let problems (words : Words.t) entry =
  match entry.errors with
  | Some _ -> [ Notice.view Warning words.check_highlighted ]
  | None -> []
