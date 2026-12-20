open Domain.User
open Platform.Encoding
open Field
open Field.GADT

let id_codec = Platform.Encoding.Codec.map id_to_int (fun v -> Id v) int_codec

let sign_in_codec =
  Codec.enum ~all:sign_ins (fun (s : sign_in) ->
      match s with Link -> "link" | Email -> "email" | Passkey -> "passkey")

module Model =
  Make
    (Domain.User)
    (struct
      let name : type a. a field -> string = function
        | FirstName -> "first_name"
        | LastName -> "last_name"
        | Email -> "email"
        | Mobile -> "mobile"
        | Language -> "language"

      let wire : type a. a field -> a wire = function
        | FirstName -> One Text.codec
        | LastName -> One Text.codec
        | Email -> One (optional Contact.email_codec)
        | Mobile -> One (optional Contact.mobile_codec)
        | Language -> One Localised.language
    end)

let encode = Model.encode
let defaults = Model.encode_field Language Language.En_gb

let parse fields =
  let open Decode in
  let+ first_name = Model.field fields FirstName
  and+ last_name = Model.field fields LastName
  and+ email = Model.field fields Email
  and+ mobile = Model.field fields Mobile
  and+ language = Model.field fields Language in
  ({
     id = ();
     first_name;
     last_name;
     email;
     mobile;
     language;
     admin = false;
     sign_in = Link;
   }
    : draft t)

let decode = strict Model.names parse
