open Common
module Service = Core.Links.Make (Context) (Persistence.Sqlite3.Stores)
module Responses = Core.Responses.Make (Context) (Persistence.Sqlite3.Stores)
module Codes = Core.Codes.Make (Context) (Persistence.Sqlite3.Stores)

let home = Path.link Path.home ()

let enter config ?user path (l : link) req =
  let%lwt () =
    match
      ( Option.fold ~none:(Domain.Auth.language l)
          ~some:(fun ((u : _ Domain.User.t), _) -> Some u.language)
          user,
        Dream.session_field req Page.Layout.language )
    with
    | Some language, None ->
        Dream.set_session_field req Page.Layout.language (Language.tag language)
    | Some _, Some _ | None, _ -> Lwt.return_unit
  in
  let%lwt response = Dream.redirect req (Path.to_string path) in
  Platform.Auth.Session.write ~secure:(Config.secure config)
    ?user:
      (Option.map
         (fun ((u : _ Domain.User.t), proof) ->
           (Domain.User.id_to_int u.id, Wire.Auth.proof.encode proof))
         user)
    response req
    (Domain.Auth.id_to_int l.id);
  Lwt.return response

let protected =
  Out.to_route ~notice:(fun l -> l.notice.sign_in_code) Path.auth_email ()

let sign_in config =
  In.param Path.auth @@ fun token req ->
  match of_token config auth_link token with
  | None -> respond req Signed_out
  | Some id -> (
      match%lwt sql req (fun ctx -> Service.get ctx id) with
      | Ok ({ users = { head; tail = [] }; _ } as l) -> (
          match (Dream.field req session, Domain.Auth.admit Link head) with
          | Some s, _ when s.user.id = head.id ->
              Dream.redirect req (Path.to_string home)
          | _, Some u -> enter config ~user:(u, Link) home l req
          | _, None -> protected req)
      | Ok l -> enter config (Path.link Path.choose ()) l req
      | Error _ -> respond req Signed_out)

let people =
  In.link @@ fun l ->
  In.unit
  @@ pipe Result.ok (fun ctx () -> Responses.people ctx l)
  @@ fun people req ->
  Out.html
    (Page.Choose.view Live
       (match Dream.field req session with Some _ -> Stayed | None -> Opened))
    people req

let choose config =
  In.link @@ fun l ->
  In.form
  @@ pipe Wire.Auth.person (fun _ user ->
      Lwt.return
        (Domain.Auth.user l user |> Option.to_result ~none:Core_error.Not_found))
  @@ fun (user : _ Domain.User.t) ->
  match Domain.Auth.admit Link user with
  | Some u -> enter config ~user:(u, Link) home l
  | None -> protected

let now () = int_of_float (Unix.time ())

let digest (config : Config.t) email user code =
  Platform.Auth.Signed.mac ~secret:config.secret
    ~purpose:
      (String.concat "-"
         [ "code"; Wire.Contact.email_codec.encode email; code ])
    (Domain.User.id_to_int user)

let fresh config email user =
  let bound = int_of_float (10. ** float_of_int Domain.Code.digits) in
  let n =
    String.fold_left (fun n c -> (n * 256) + Char.code c) 0 (Dream.random 4)
  in
  let code = Printf.sprintf "%0*d" Domain.Code.digits (n mod bound) in
  (code, digest config email user code)

let page (config : Config.t) req =
  match config.passkeys with
  | Some webauthn ->
      let%lwt passkey = Challenge.issue webauthn req in
      Out.static (Page.Sign_in.email ~passkey) req
  | None -> Out.static (Page.Sign_in.email ?passkey:None) req

let prove config (s : session) proof inner req =
  let%lwt response = inner req in
  Platform.Auth.Session.write ~secure:(Config.secure config)
    ~user:(Domain.User.id_to_int s.user.id, Wire.Auth.proof.encode proof)
    response req
    (Domain.Auth.id_to_int s.link.id);
  Lwt.return response

let email config =
  In.form @@ fun fields req ->
  match Wire.Auth.email fields with
  | Error _ -> Out.to_route Path.auth_email () req
  | Ok e -> (
      match%lwt
        sql req (fun ctx ->
            Codes.create ctx ~now:(now ()) ~fresh:(fresh config e) e)
      with
      | Error err -> respond req (Failed err)
      | Ok codes ->
          Lwt.async (fun () ->
              match codes with
              | [] -> Lwt.return_unit
              | _ :: _ ->
                  Lwt.map ignore
                    (deliver config
                       (Page.Mail.code (lang req) ~origin:config.origin e
                          (List.map
                             (fun ((u : _ Domain.User.t), code) ->
                               (Domain.Text.to_string u.first_name, code))
                             codes))));
          Out.html (Page.Sign_in.code None) e req)

let code config =
  In.form @@ fun fields req ->
  match Wire.Auth.entered fields with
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
      | Ok (u, l) -> enter config ~user:(u, Email) home l req
      | Error Core_error.Not_found ->
          Out.html
            (Page.Sign_in.code (Some (fun l -> l.notice.code_wrong)))
            e req
      | Error err -> respond req (Failed err))

let identify (config : Config.t) inner req =
  Option.iter (Dream.set_field req maps) config.maps;
  match Platform.Auth.Session.read ~secure:(Config.secure config) req with
  | None -> inner req
  | Some (id, user) ->
      let%lwt found =
        sql req (fun ctx ->
            Service.identify ctx (Domain.Auth.Id id)
              (Option.bind user (fun (u, proof) ->
                   Result.to_option
                     (Result.map
                        (fun p -> (Domain.User.Id u, p))
                        (Option.fold ~none:(Ok Domain.Auth.Link)
                           ~some:Wire.Auth.proof.decode proof)))))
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
