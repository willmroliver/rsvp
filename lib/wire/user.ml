open Domain.User
open Platform.Encoding
open Field
open Field.GADT

let id_codec = Platform.Encoding.Codec.map id_to_int (fun v -> Id v) int_codec

module Model =
  Make
    (struct
      include Domain.User

      type 'k t = 'k user
    end)
    (struct
      let name : type a. a field -> string = function
        | FirstName -> "first_name"
        | LastName -> "last_name"
        | Email -> "email"
        | Mobile -> "mobile"

      let wire : type a. a field -> a wire = function
        | FirstName -> One Domain.Text.codec
        | LastName -> One Domain.Text.codec
        | Email -> One (optional Contact.email_codec)
        | Mobile -> One (optional Contact.mobile_codec)
    end)

let encode = Model.encode

let parse fields =
  let open Decode in
  let+ first_name = Model.field fields FirstName
  and+ last_name = Model.field fields LastName
  and+ email = Model.field fields Email
  and+ mobile = Model.field fields Mobile in
  ({ id = (); first_name; last_name; email; mobile; admin = false }
    : draft user)

let decode = strict Model.names parse
