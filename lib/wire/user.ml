open Domain.User
open Encoding
open Field
open Field.GADT

let id_codec = Encoding.Codec.map Id.to_int Id.of_int int_codec
let prefix = "user"

let group_codec keys =
  Codec.map
    (function Everyone -> [] | Only ks -> Proof.Lists.to_list ks)
    (fun ks -> Option.fold ~none:everyone ~some:only (Proof.Lists.of_list ks))
    keys

let sign_in_codec =
  Codec.enum ~all:sign_ins (fun (s : sign_in) ->
      match s with Link -> "link" | Email -> "email" | Passkey -> "passkey")

module Model =
  Make
    (struct
      type 'k t = profile
      type 'a field = 'a Domain.User.field
      type any = Domain.User.any = Any : _ field -> any

      let all = all
      let get = get
    end)
    (struct
      let name : type a. a field -> string = function
        | FirstName -> "first_name"
        | LastName -> "last_name"
        | Email -> "email"
        | Mobile -> "mobile"
        | Language -> "language"

      let wire : type a. a field -> a wire = function
        | FirstName -> One Text.codec
        | LastName -> One (optional Text.codec)
        | Email -> One (optional Contact.email_codec)
        | Mobile -> One (optional Contact.mobile_codec)
        | Language -> One Localised.language_codec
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
  { first_name; last_name; email; mobile; language }

let decode = strict Model.names parse
let names = List.map (fun (Any f) -> Model.name f)

let changes editable fields =
  Decode.all
    (List.map
       (fun (Any f) ->
         Result.map (fun v -> Change (f, v)) (Model.field fields f))
       editable)
