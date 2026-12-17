open Domain.Auth
open Platform.Encoding
open Field

let id_codec = Platform.Encoding.Codec.map id_to_int (fun v -> Id v) int_codec
let users = "users"
let user = "user"
let chosen fields = one User.id_codec fields user
let person = strict [ user ] chosen

let email =
  let name = User.Model.name Domain.User.Email in
  strict [ name ] (fun fields -> one Contact.email_codec fields name)

let encode (l : _ link) =
  List.map
    (fun (u : _ Domain.User.t) -> (users, User.id_codec.encode u.id))
    (Platform.Proof.Lists.to_list l.users)

let decode =
  strict [ users ] (fun fields ->
      (many User.id_codec).decode (Decode.values fields users)
      |> Result.map_error (fun m -> Error.one users (Invalid m)))
