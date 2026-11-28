open Common
module Repo = Persistence.Sqlite3.Repo

let year = 365. *. 24. *. 60. *. 60.

let sign_in =
  In.param Path.auth @@ fun token req ->
  match link_of token with
  | None -> respond req Signed_out
  | Some id -> (
      match%lwt sql req (fun ctx -> Repo.Links.get ~db:ctx.db id) with
      | Ok link when link.users <> [] ->
          let%lwt response =
            Dream.redirect req (Path.to_string (Path.link Path.home ()))
          in
          Dream.set_cookie response req cookie
            (Wire.Auth.id_codec.encode id)
            ~max_age:year ~http_only:true ~same_site:(Some `Lax);
          Lwt.return response
      | _ -> respond req Signed_out)
