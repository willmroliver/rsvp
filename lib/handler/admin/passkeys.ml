open Persistence.Sqlite3
open Common
module Service = Core.Admin.Passkeys.Make (Context) (Stores)

let challenge = "passkey"

let show webauthn =
  In.session @@ fun s ->
  In.unit
  @@ pipe Result.ok (fun ctx () -> Service.list ctx s.user.id)
  @@ fun passkeys req ->
  let encoded = Dream.to_base64url (Dream.random 32) in
  let%lwt () = Dream.set_session_field req challenge encoded in
  Out.html
    (Page.Admin.Passkeys.view ~rp:(Webauthn.rpid webauthn) ~challenge:encoded
       s.user)
    (List.map
       (fun (p : _ Domain.Passkey.t) -> Dream.to_base64url p.credential)
       passkeys)
    req

let challenged pipeline =
  In.source
    (fun req ->
      let found = Dream.session_field req challenge in
      let%lwt () = Dream.drop_session_field req challenge in
      Option.bind found Dream.from_base64url
      |> Fun.flip Option.bind Webauthn.challenge_of_string
      |> Option.to_result ~none:Stale
      |> Lwt.return)
    pipeline

let decode ceremony fields =
  let name = Page.Admin.Passkeys.response in
  Result.bind
    (Platform.Encoding.Field.one Platform.Encoding.Codec.identity fields name)
    (fun r ->
      Result.map_error (fun m -> Wire_error.one name (Invalid m)) (ceremony r))

let enter config notice (s : session) id req =
  Out.notice req (Some notice);
  Auth.enter config
    ~user:(s.user, Domain.Auth.Passkey id)
    (Path.link Path.admin_households ())
    s.link req

let create config webauthn =
  In.session @@ fun s ->
  challenged @@ fun c ->
  In.form
  @@ pipe
       (decode (Platform.Auth.Passkey.register webauthn c))
       (fun ctx (credential, key, counter) ->
         Service.create ctx
           (match s.proof with Passkey k -> Some k | Link | Email -> None)
           { id = (); user = s.user.id; credential; key; counter })
  @@ enter config (fun l -> l.notice.passkey_registered) s

let verify config webauthn =
  In.session @@ fun s ->
  challenged @@ fun c ->
  In.form
  @@ In.load (fun ctx -> Service.list ctx s.user.id)
  @@ fun passkeys ->
  pipe
    (decode
       (Platform.Auth.Passkey.verify webauthn c
          (List.map
             (fun (p : _ Domain.Passkey.t) -> (p, p.key, p.counter))
             passkeys)))
    (fun ctx ((p : _ Domain.Passkey.t), counter) ->
      Service.update ctx { p with counter })
  @@ enter config (fun l -> l.notice.passkey_verified) s

let delete =
  In.session @@ fun s ->
  In.param Path.admin_user_passkeys_delete @@ fun id ->
  In.form
  @@ pipe (fun _ -> Ok id) (fun ctx id -> Service.delete ctx ~by:s.user.id id)
  @@ Out.to_route
       ~notice:(fun l -> l.notice.passkeys_deleted)
       Path.admin_household
