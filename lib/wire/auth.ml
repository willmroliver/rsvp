open Domain.Auth
open Platform.Encoding
open Field

let id_codec = Platform.Encoding.Codec.map id_to_int (fun v -> Id v) int_codec

let proof =
  Codec.
    {
      encode =
        (function
        | Link -> "link"
        | Email -> "email"
        | Passkey k -> string_of_int (Domain.Passkey.id_to_int k));
      decode =
        (function
        | "link" -> Ok Link
        | "email" -> Ok Email
        | v ->
            Option.to_result ~none:("not a proof: " ^ v)
              (Option.map
                 (fun k -> Passkey (Domain.Passkey.Id k))
                 (int_of_string_opt v)));
    }

let users = "users"
let user = "user"
let chosen fields = one User.id_codec fields user
let person = strict [ user ] chosen
let address = User.Model.name Domain.User.Email

let email =
  strict [ address ] (fun fields -> one Contact.email_codec fields address)

let code = "code"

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

let entered =
  strict [ address; code ] (fun fields ->
      let open Decode in
      let+ e = one Contact.email_codec fields address
      and+ c = one code_codec fields code in
      (e, c))

let encode (l : _ link) =
  List.map
    (fun (u : _ Domain.User.t) -> (users, User.id_codec.encode u.id))
    (Platform.Proof.Lists.to_list l.users)

let decode =
  strict [ users ] (fun fields ->
      (many User.id_codec).decode (Decode.values fields users)
      |> Result.map_error (fun m -> Error.one users (Invalid m)))
