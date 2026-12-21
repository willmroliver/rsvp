open Proof.Strings

type t = string_proof trimmed non_empty Proof.Strings.t

let parse s = non_empty @@ trim @@ of_string s
let to_string = Proof.Strings.to_string
let local language t = to_string (Localised.get language t)
