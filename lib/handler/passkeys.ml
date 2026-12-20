open Common
open Challenge
module Service = Core.Passkeys.Make (Context) (Persistence.Sqlite3.Stores)

let save config webauthn =
  In.session @@ fun s ->
  challenged @@ fun c ->
  In.form
  @@ pipe
       (decode (Platform.Auth.Passkey.register webauthn c))
       (fun ctx (credential, key, counter) ->
         Service.create ctx
           (match s.proof with Passkey k -> Some k | Link | Email -> None)
           { id = (); user = s.user.id; credential; key; counter })
  @@ fun id ->
  Auth.prove config s (Passkey id)
    (Out.to_route ~notice:(fun l -> l.notice.passkey_registered) Path.home ())

let sign_in config webauthn =
  challenged @@ fun c ->
  In.form @@ fun fields req ->
  let owner =
    Result.to_option
      (Platform.Encoding.Field.one Platform.Encoding.Codec.identity fields
         Page.Part.Passkey.response)
    |> Fun.flip Option.bind (fun r ->
        Option.map (fun handle -> (r, handle)) (Platform.Auth.Passkey.owner r))
    |> Fun.flip Option.bind (fun (r, handle) ->
        Option.map
          (fun u -> (r, u))
          (Result.to_option (Wire.User.id_codec.decode handle)))
  in
  match owner with
  | None -> respond req Signed_out
  | Some (r, user) -> (
      match%lwt sql req (fun ctx -> Service.owned ctx user) with
      | Error _ -> respond req Signed_out
      | Ok ((u, l), passkeys) -> (
          match
            Platform.Auth.Passkey.verify webauthn c
              (List.map
                 (fun (p : _ Domain.Passkey.t) -> (p, p.key, p.counter))
                 passkeys)
              r
          with
          | Error _ -> respond req Signed_out
          | Ok (p, counter) -> (
              match%lwt
                sql req (fun ctx -> Service.update ctx { p with counter })
              with
              | Ok id -> Auth.enter config ~user:(u, Passkey id) Auth.home l req
              | Error e -> respond req (Failed e))))
