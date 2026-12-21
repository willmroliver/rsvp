open Persistence.Sqlite3
open Common
module Service = Core.Passkeys.Make (Context) (Stores)
open Challenge

let show webauthn =
  In.session @@ fun s ->
  In.unit
  @@ pipe Result.ok (fun ctx () -> Service.list ctx s.user.id)
  @@ fun passkeys req ->
  let%lwt challenge, rp = Challenge.issue webauthn req in
  Out.html
    (Page.Admin.Passkeys.view ~rp ~challenge s.user)
    (List.map
       (fun (p : _ Domain.Passkey.t) -> Dream.to_base64url p.credential)
       passkeys)
    req

let enter config notice (s : session) id req =
  Out.notice req (Some notice);
  Auth.enter config
    ~user:(s.user, Domain.Auth.Passkey id)
    ~path:(Path.link Path.admin_households ())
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

let reset =
  In.session @@ fun s ->
  In.param Path.admin_user_sign_in_reset @@ fun id ->
  In.form
  @@ pipe (fun _ -> Ok id) (fun ctx id -> Service.delete ctx ~by:s.user.id id)
  @@ Out.to_route ~notice:(fun l -> l.notice.sign_in_reset) Path.admin_household
