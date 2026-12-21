module Lists = Proof.Lists

type reason = Missing | Duplicate | Unexpected | Invalid of string
type t = { field : string; reason : reason }
type errors = t Lists.non_empty

let one field reason = Lists.singleton { field; reason }

let reason_to_string = function
  | Missing -> "missing"
  | Duplicate -> "given more than once"
  | Unexpected -> "unexpected"
  | Invalid m -> m

let to_string { field; reason } = field ^ ": " ^ reason_to_string reason

let errors_to_string es =
  String.concat ", " @@ List.map to_string @@ Lists.to_list es

let for_field (es : errors) name =
  List.find_map
    (fun e -> if e.field = name then Some e.reason else None)
    (Lists.to_list es)
