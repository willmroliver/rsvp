open Common

let field = "passkey"

let issue webauthn req =
  let encoded = Dream.to_base64url (Dream.random 32) in
  let%lwt () = Dream.set_session_field req field encoded in
  Lwt.return (encoded, Webauthn.rpid webauthn)

let challenged pipeline =
  In.source
    (fun req ->
      let found = Dream.session_field req field in
      let%lwt () = Dream.drop_session_field req field in
      Option.bind found Dream.from_base64url
      |> Fun.flip Option.bind Webauthn.challenge_of_string
      |> Option.to_result ~none:Stale
      |> Lwt.return)
    pipeline

let decode ceremony fields =
  let name = Page.Part.Passkey.response in
  Result.bind
    (Platform.Encoding.Field.one Platform.Encoding.Codec.identity fields name)
    (fun r ->
      Result.map_error (fun m -> Wire_error.one name (Invalid m)) (ceremony r))
