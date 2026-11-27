type email

type email_error =
  | EmailEmpty
  | EmailMissingAt
  | EmailBadSymbol of char * int
  | EmailBadDomain

val parse_email : string -> (email, email_error) result
val email_to_string : email -> string

type mobile

type mobile_error =
  | MobileEmpty
  | MobileBadSymbol of char * int
  | MobileLength of int

val parse_mobile : string -> (mobile, mobile_error) result
val mobile_to_string : mobile -> string
