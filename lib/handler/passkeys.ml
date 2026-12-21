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

let owner fields =
  let open Option.Syntax in
  let* response =
    Result.to_option
      (Platform.Encoding.Field.one Platform.Encoding.Codec.identity fields
         Page.Part.Passkey.response)
  in
  let* handle = Platform.Auth.Passkey.owner response in
  let+ user = Result.to_option (Wire.User.id_codec.decode handle) in
  (response, user)

let sign_in config webauthn =
  challenged @@ fun c ->
  In.form @@ fun fields req ->
  match owner fields with
  | None -> respond req Signed_out
  | Some (response, user) -> (
      match%lwt
        sql req (fun ctx ->
            let open Lwt_result.Syntax in
            let* person, passkeys = Service.owned ctx user in
            let* p, counter =
              Lwt.return
                (Platform.Auth.Passkey.verify webauthn c
                   (List.map
                      (fun (p : _ Domain.Passkey.t) -> (p, p.key, p.counter))
                      passkeys)
                   response
                |> Result.map_error (Fun.const Core_error.Not_found))
            in
            let+ id = Service.update ctx { p with counter } in
            (person, id))
      with
      | Ok ((u, l), id) ->
          Auth.enter config ~user:(u, Passkey id) Auth.home l req
      | Error Core_error.Not_found -> respond req Signed_out
      | Error e -> respond req (Failed e))
