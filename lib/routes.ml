let get route handler = Dream.get (Path.pattern route) handler
let post route handler = Dream.post (Path.pattern route) handler

let router =
  Dream.router
    [
      Dream.get "/static/**" @@ Dream.static "static";
      get Path.stylesheet Handler.Site.stylesheet;
      get Path.home Handler.Site.home;
      post Path.theme Handler.Site.theme;
      get Path.rsvp Handler.Rsvp.get;
      post Path.rsvp Handler.Rsvp.post;
      get Path.admin_users Handler.Admin.Users.list;
      post Path.admin_users Handler.Admin.Users.create;
      get Path.admin_user_new Handler.Admin.Users.new_;
      get Path.admin_user Handler.Admin.Users.show;
      post Path.admin_user Handler.Admin.Users.update;
      post Path.admin_user_delete Handler.Admin.Users.delete;
      get Path.admin_rsvps Handler.Admin.Rsvps.list;
      Dream.any "/**" Handler.Common.not_found;
    ]

let start () =
  let db_uri =
    Option.value ~default:"sqlite3:./data/db.sqlite3" (Sys.getenv_opt "DB")
  in
  (match Lwt_main.run (Persistence.Sqlite3.Migrate.run db_uri) with
  | Ok () -> ()
  | Error (`Newer_version_than_supported _) ->
      failwith "newer version than supported"
  | Error (#Caqti_error.t as e) -> failwith (Caqti_error.show e));
  let port =
    Option.value ~default:8080
      (Option.bind (Sys.getenv_opt "PORT") int_of_string_opt)
  in
  Dream.run ~interface:"0.0.0.0" ~port
  @@ Dream.logger @@ Dream.sql_pool db_uri @@ Dream.memory_sessions @@ router
