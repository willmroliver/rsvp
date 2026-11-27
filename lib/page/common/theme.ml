type t = Light | Dark | Default

let of_string = function "light" -> Light | "dark" -> Dark | _ -> Default

let to_string = function
  | Light -> "light"
  | Dark -> "dark"
  | Default -> "default"
