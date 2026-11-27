open Domain.User
open Common
open Basic
open Basic.GADT

let id_codec = Tool.Codec.map id_to_int (fun v -> Id v) int_codec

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
        | AddressID -> "address_id"

      let wire : type a. a field -> a wire = function
        | FirstName -> One text_codec
        | LastName -> One text_codec
        | Email -> One (optional Contact.email_codec)
        | Mobile -> One (optional Contact.mobile_codec)
        | AddressID -> One (optional Location.id_codec)
    end)

let decode fields =
  let open Decode in
  let+ () = Model.known fields
  and+ first_name = Model.field fields FirstName
  and+ last_name = Model.field fields LastName
  and+ email = Model.field fields Email
  and+ mobile = Model.field fields Mobile
  and+ address_id = Model.field fields AddressID in
  ({ id = (); first_name; last_name; email; mobile; address_id } : draft user)
