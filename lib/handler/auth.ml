open Common
module Service = Core.Links.Make (Context) (Persistence.Sqlite3.Stores)
module Responses = Core.Responses.Make (Context) (Persistence.Sqlite3.Stores)
module Codes = Core.Codes.Make (Context) (Persistence.Sqlite3.Stores)

let home = Path.link Path.home ()

let write config ?user response req (l : link) =
  Platform.Auth.Session.write ~secure:(Config.secure config)
    ?user:
      (Option.map
         (fun ((u : Domain.User.t), proof) ->
           (Domain.User.Id.to_int u.id, Wire.Auth.proof_codec.encode proof))
         user)
    response req
    (Domain.Auth.Id.to_int l.id)

let onward req =
  let path =
    Option.bind (Dream.session_field req Wire.Auth.destination) Path.local
  in
  let%lwt () = Dream.drop_session_field req Wire.Auth.destination in
  Lwt.return (Option.value ~default:home path)

let arrive config user path (l : link) req =
  let%lwt () =
    match
      ( Option.fold ~none:(Domain.Auth.language l)
          ~some:(fun ((u : Domain.User.t), _) -> Some u.profile.language)
          user,
        Dream.session_field req Page.Layout.language )
    with
    | Some language, None ->
        Dream.set_session_field req Page.Layout.language (Language.tag language)
    | Some _, Some _ | None, _ -> Lwt.return_unit
  in
  let%lwt response = Dream.redirect req (Path.to_string path) in
  write config ?user response req l;
  Lwt.return response

let enter config ?path ~user l req =
  let%lwt path =
    match path with Some p -> Lwt.return p | None -> onward req
  in
  arrive config (Some user) path l req

let enter_shared config l req =
  arrive config None (Path.link Path.choose ()) l req

let to_login =
  Out.to_route ~notice:(fun l -> l.notice.sign_in_code) Path.auth_email ()

let sign_in config =
  In.param Path.auth @@ fun token req ->
  let%lwt () =
    match Option.bind (Dream.query req Wire.Auth.destination) Path.local with
    | Some path -> set_destination req path
    | None -> Lwt.return_unit
  in
  match of_token config auth_link token with
  | None -> respond req Signed_out
  | Some id -> (
      match%lwt sql req (fun ctx -> Service.get ctx id) with
      | Ok ({ users = { head; tail = [] }; _ } as l) -> (
          match (Dream.field req session, Domain.Auth.admit Link head) with
          | Some s, _ when s.user.id = head.id ->
              let%lwt path = onward req in
              Dream.redirect req (Path.to_string path)
          | _, Admitted -> enter config ~user:(head, Link) l req
          | _, Moved_on -> to_login req)
      | Ok l -> enter_shared config l req
      | Error _ -> respond req Signed_out)

let select_user config =
  In.link @@ fun l ->
  match l.users with
  | { head; tail = [] } -> (
      match Domain.Auth.admit Link head with
      | Admitted -> enter config ~user:(head, Link) l
      | Moved_on -> to_login)
  | _ ->
      In.unit
      @@ pipe Result.ok (fun ctx () -> Responses.people ctx l)
      @@ fun people req ->
      Out.html
        (Page.Choose.view Live
           (match Dream.field req session with
           | Some _ -> Stayed
           | None -> Opened))
        people req

let choose config =
  In.link @@ fun l ->
  In.form
  @@ pipe Wire.Auth.person (fun _ user ->
      Lwt.return
        (Domain.Auth.user l user |> Option.to_result ~none:Core_error.Not_found))
  @@ fun (user : Domain.User.t) ->
  match Domain.Auth.admit Link user with
  | Admitted -> enter config ~user:(user, Link) l
  | Moved_on -> to_login

let now () = int_of_float (Unix.time ())

let digest (config : Config.t) email user code =
  Platform.Auth.Signed.mac ~secret:config.secret
    ~purpose:
      (String.concat "-"
         [ "code"; Wire.Contact.email_codec.encode email; code ])
    (Domain.User.Id.to_int user)

let fresh config email user =
  let code = Platform.Auth.Code.fresh ~digits:Domain.Code.digits in
  (code, digest config email user code)

let send_otp (config : Config.t) req purpose email codes =
  match codes with
  | [] -> ()
  | _ :: _ ->
      Lwt.async (fun () ->
          match%lwt
            Mail.deliver config
              (Page.Mail.code (lang req) ~origin:config.origin purpose email
                 (List.map
                    (fun ((u : Domain.User.t), code) ->
                      (Domain.Text.to_string u.profile.first_name, code))
                    codes))
          with
          | Ok () -> Lwt.return_unit
          | Error reason ->
              Dream.log "sign-in codes for users %s not sent: %s"
                (String.concat ", "
                   (List.map
                      (fun ((u : Domain.User.t), _) ->
                        string_of_int (Domain.User.Id.to_int u.id))
                      codes))
                reason;
              Lwt.return_unit)

let email (config : Config.t) req =
  match config.passkeys with
  | Some webauthn ->
      let%lwt passkey = Challenge.issue webauthn req in
      Out.static (Page.Sign_in.email ~passkey) req
  | None -> Out.static (Page.Sign_in.email ?passkey:None) req

let prove config (s : session) proof inner req =
  let%lwt response = inner req in
  write config ~user:(s.user, proof) response req s.link;
  Lwt.return response

let request_otp config =
  In.form @@ fun fields req ->
  match Wire.Auth.decode_email fields with
  | Error _ -> Out.to_route Path.auth_email () req
  | Ok e -> (
      match%lwt
        sql req (fun ctx ->
            Codes.create ctx ~now:(now ()) ~fresh:(fresh config e) e)
      with
      | Error err -> respond req (Failed err)
      | Ok codes ->
          send_otp config req Sign_in e codes;
          Out.html (Page.Sign_in.code ?notice:None) e req)

let enter_otp =
  In.query @@ fun fields req ->
  match Wire.Auth.decode_entered fields with
  | Error _ -> Out.to_route Path.auth_email () req
  | Ok (e, code) ->
      Out.html
        (Page.Sign_in.code ~entry:(Entry.of_values [ (Wire.Auth.code, code) ]))
        e req

let verify_otp config =
  In.form @@ fun fields req ->
  match Wire.Auth.decode_entered fields with
  | Error _ -> Out.to_route Path.auth_email () req
  | Ok (e, code) -> (
      match%lwt
        sql req (fun ctx ->
            Codes.verify ctx ~now:(now ())
              ~matches:(fun (c : _ Domain.Code.t) ->
                Platform.Auth.Signed.equal c.digest
                  (digest config e c.user code))
              e)
      with
      | Ok (Some (u, l)) -> enter config ~user:(u, Email) l req
      | Ok None ->
          Out.html
            (Page.Sign_in.code ~notice:(fun l -> l.notice.code_wrong))
            e req
      | Error err -> respond req (Failed err))

let identify (config : Config.t) inner req =
  Option.iter (Dream.set_field req maps) config.maps;
  Dream.set_field req images config.images;
  match Platform.Auth.Session.read ~secure:(Config.secure config) req with
  | None -> inner req
  | Some (id, user) ->
      let claimed =
        let open Option.Syntax in
        let* u, proof = user in
        let+ p =
          Result.to_option
            (Option.fold ~none:(Ok Domain.Auth.Link)
               ~some:Wire.Auth.proof_codec.decode proof)
        in
        (Domain.User.Id.of_int u, p)
      in
      let%lwt found =
        sql req (fun ctx ->
            Service.identify ctx (Domain.Auth.Id.of_int id) claimed)
      in
      Result.iter
        (fun ((l : link), user) ->
          Dream.set_field req link l;
          Option.iter
            (fun (user, proof) ->
              Dream.set_field req session { link = l; user; proof })
            user)
        found;
      inner req
