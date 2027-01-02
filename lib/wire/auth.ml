open Domain.Auth
open Encoding
open Field

let id_codec = Encoding.Codec.map Id.to_int Id.of_int int_codec

let proof_codec =
  Codec.
    {
      encode =
        (function
        | Link -> "link"
        | Email -> "email"
        | Passkey k -> string_of_int (Domain.Passkey.Id.to_int k));
      decode =
        (function
        | "link" -> Ok Link
        | "email" -> Ok Email
        | v ->
            Option.to_result ~none:("not a proof: " ^ v)
              (Option.map
                 (fun k -> Passkey (Domain.Passkey.Id.of_int k))
                 (int_of_string_opt v)));
    }

let users = "users"
let user = "user"
let chosen fields = one User.id_codec fields user
let person = strict [ user ] chosen
let email = User.Model.name Domain.User.Email

let decode_email =
  strict [ email ] (fun fields -> one Contact.email_codec fields email)

let code = "code"
let destination = "to"

let code_codec =
  Codec.
    {
      encode = Fun.id;
      decode =
        (fun v ->
          let digits = String.concat "" (String.split_on_char ' ' v) in
          if
            String.length digits = Domain.Code.digits
            && String.for_all (fun c -> c >= '0' && c <= '9') digits
          then Ok digits
          else Error "not a code");
    }

let encode_entered (e, c) =
  [ (email, Contact.email_codec.encode e); (code, code_codec.encode c) ]

let decode_entered =
  strict [ email; code ] (fun fields ->
      let open Decode in
      let+ e = one Contact.email_codec fields email
      and+ c = one code_codec fields code in
      (e, c))

let encode (l : _ link) =
  List.map
    (fun (u : Domain.User.t) -> (users, User.id_codec.encode u.id))
    (Proof.Lists.to_list l.users)

let decode = strict [ users ] (fun fields -> values User.id_codec fields users)
