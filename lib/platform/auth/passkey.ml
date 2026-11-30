let ( let* ) = Result.bind
let explain r = Result.map_error (Format.asprintf "%a" Webauthn.pp_error) r

let present expected used user_present count =
  match (Webauthn.challenge_equal used expected, user_present) with
  | true, true -> Ok (Int32.to_int count)
  | false, _ -> Error "answers another challenge"
  | true, false -> Error "user not present"

let register webauthn challenge response =
  let* response = explain (Webauthn.register_response_of_string response) in
  let* used, (r : Webauthn.registration) =
    explain (Webauthn.register webauthn response)
  in
  let* counter = present challenge used r.user_present r.sign_count in
  Ok
    ( r.attested_credential_data.credential_id,
      Mirage_crypto_ec.P256.Dsa.pub_to_octets
        r.attested_credential_data.public_key,
      counter )

let verify webauthn challenge keys response =
  let* response = explain (Webauthn.authenticate_response_of_string response) in
  let* id, counter, (used, (a : Webauthn.authentication)) =
    Option.to_result ~none:"signed by none of the keys"
      (List.find_map
         (fun (id, key, counter) ->
           Option.bind
             (Result.to_option (Mirage_crypto_ec.P256.Dsa.pub_of_octets key))
             (fun key ->
               Result.to_option (Webauthn.authenticate webauthn key response))
           |> Option.map (fun signed -> (id, counter, signed)))
         keys)
  in
  let* next = present challenge used a.user_present a.sign_count in
  if next > counter || (next = 0 && counter = 0) then Ok (id, next)
  else Error "the signature counter did not increase"
