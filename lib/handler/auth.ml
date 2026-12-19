open Common
module Repo = Persistence.Sqlite3.Repo
module Responses = Core.Responses.Make (Context) (Persistence.Sqlite3.Stores)

let home = Path.link Path.home ()

let enter config ?user path (l : link) req =
  let%lwt () =
    match (user, Dream.session_field req Page.Layout.language) with
    | Some ((u : _ Domain.User.t), _), None ->
        Dream.set_session_field req Page.Layout.language
          (Language.tag u.language)
    | Some _, Some _ | None, _ -> Lwt.return_unit
  in
  let%lwt response = Dream.redirect req (Path.to_string path) in
  Platform.Auth.Session.write ~secure:(Config.secure config)
    ?user:
      (Option.map
         (fun ((u : _ Domain.User.t), key) ->
           (Domain.User.id_to_int u.id, Option.map Domain.Passkey.id_to_int key))
         user)
    response req
    (Domain.Auth.id_to_int l.id);
  Lwt.return response

let sign_in config =
  In.param Path.auth @@ fun token req ->
  match of_token config auth_link token with
  | None -> respond req Signed_out
  | Some id -> (
      match%lwt sql req (fun ctx -> Repo.Links.get ~db:ctx.db id) with
      | Ok ({ users = { head; tail = [] }; _ } as l) ->
          enter config ~user:(head, None) home l req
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
  @@ fun (user : _ Domain.User.t) -> enter config ~user:(user, None) home l

let email config =
  In.form @@ fun fields req ->
  let sent =
    Out.to_route ~notice:(fun l -> l.notice.link_emailed) Path.home ()
  in
  match Wire.Auth.email fields with
  | Error _ -> sent req
  | Ok e -> (
      match%lwt
        sql req (fun ctx ->
            let open Lwt_result.Syntax in
            let* found = Repo.Links.of_email ~db:ctx.db e in
            let* letter = Mails.of_hook ctx Invited in
            let+ recipients =
              Mails.recipients ctx (List.map (fun (u, l) -> (u, e, l)) found)
            in
            (letter, recipients))
      with
      | Error err -> respond req (Failed err)
      | Ok (letter, recipients) ->
          Lwt.async (fun () ->
              Lwt_list.iter_s
                (fun r -> Lwt.map ignore (send config req letter r))
                recipients);
          sent req)
