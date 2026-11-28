open Html
open Component
module Error = Wire.Common.Error

type t = { values : (string * string) list; errors : Error.errors option }

let blank = { values = []; errors = None }
let of_values values = { values; errors = None }
let invalid values errors = { values; errors = Some errors }
let has_errors entry = Option.is_some entry.errors
let values entry name = Wire.Common.Decode.values entry.values name
let value entry name = match values entry name with v :: _ -> v | [] -> ""

let reason entry name =
  Option.bind entry.errors (fun es -> Error.for_field es name)

let problems entry =
  if has_errors entry then
    [ Notice.view Warning "Please check the highlighted answers below." ]
  else []
