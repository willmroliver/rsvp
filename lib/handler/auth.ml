open Common
module Repo = Persistence.Sqlite3.Repo
module Session = Platform.Auth.Session
module Responses = Core.Responses.Make (Context) (Persistence.Sqlite3.Stores)

let home = Path.to_string (Path.link Path.home ())

let enter config ?user (l : link) req =
  let%lwt response = Dream.redirect req home in
  Session.write ~secure:(Config.secure config)
    ?user:(Option.map Domain.User.id_to_int user)
    response req
    (Domain.Auth.id_to_int l.id);
  Lwt.return response

let sign_in config =
  In.param Path.auth @@ fun token req ->
  match link_of config token with
  | None -> respond req Signed_out
  | Some id -> (
      match%lwt sql req (fun ctx -> Repo.Links.get ~db:ctx.db id) with
      | Ok ({ users = { head; tail = [] }; _ } as l) ->
          enter config ~user:head.id l req
      | Ok l ->
          let%lwt response =
            Dream.redirect req (Path.to_string (Path.link Path.choose ()))
          in
          Session.write ~secure:(Config.secure config) response req
            (Domain.Auth.id_to_int l.id);
          Lwt.return response
      | Error _ -> respond req Signed_out)

let people =
  In.link @@ fun l ->
  In.unit
  @@ pipe Result.ok (fun ctx () -> Responses.get ctx l)
  @@ Out.html Page.Choose.view

let choose config =
  In.link @@ fun l ->
  In.form
  @@ pipe Wire.Auth.person (fun _ user ->
      Lwt.return
        (Domain.Auth.user l user |> Option.to_result ~none:Core_error.Not_found))
  @@ fun (user : _ Domain.User.t) -> enter config ~user:user.id l
