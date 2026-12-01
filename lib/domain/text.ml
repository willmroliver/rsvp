open Platform.Proof.Strings

type t = string_proof trimmed non_empty Platform.Proof.Strings.t

let parse s = non_empty @@ trim @@ of_string s
let to_string = Platform.Proof.Strings.to_string

let codec =
  Platform.Encoding.Codec.
    {
      encode = to_string;
      decode = (fun v -> parse v |> Option.to_result ~none:"empty");
    }

let local language t = to_string (Localised.get language t)
