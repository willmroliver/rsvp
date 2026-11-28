type t = Not_found | Conflict of string | Backend of string

let to_string = function
  | Not_found -> "not found"
  | Conflict m -> "conflict: " ^ m
  | Backend m -> "backend: " ^ m
