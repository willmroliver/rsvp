let fields kvs =
  "{ " ^ String.concat "; " (List.map (fun (k, v) -> k ^ "=" ^ v) kvs) ^ " }"

let string = Printf.sprintf "%S"
let datetime = Wire.Calendar.codec.encode
let span s = String.concat " to " (Wire.Calendar.span_codec.encode s)
let user g = fields @@ Wire.User.encode g
let settings s = fields @@ Wire.Household.encode s
let event e = fields @@ Wire.Event.encode Language.En_gb e

let question q =
  fields @@ Wire.Form.Question.encode Language.En_gb ~key:(Fun.const "") q

let expr text = (Wire.Mail.expr_codec text).encode
let errors = Encoding.Error.errors_to_string

let result ok err = function
  | Ok v -> "Ok " ^ ok v
  | Error e -> "Error " ^ err e

let list f l = "[" ^ String.concat "; " (List.map f l) ^ "]"
let pair f g (a, b) = "(" ^ f a ^ ", " ^ g b ^ ")"

let email_error : Domain.Contact.email_error -> string = function
  | EmailEmpty -> "EmailEmpty"
  | EmailMissingAt -> "EmailMissingAt"
  | EmailBadSymbol (c, i) -> Printf.sprintf "EmailBadSymbol (%C, %d)" c i
  | EmailBadDomain -> "EmailBadDomain"

let mobile_error : Domain.Contact.mobile_error -> string = function
  | MobileEmpty -> "MobileEmpty"
  | MobileBadSymbol (c, i) -> Printf.sprintf "MobileBadSymbol (%C, %d)" c i
  | MobileLength n -> Printf.sprintf "MobileLength %d" n
