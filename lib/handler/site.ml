open Common

let home =
  In.session @@ fun s ->
  In.unit
  @@ pipe Result.ok (fun ctx () -> Responses.Service.of_user ctx s.user)
  @@ fun rows ->
  match Domain.Welcome.start s.user rows with
  | Some _ -> Out.to_route Path.welcome ()
  | None -> Out.html Page.Home.view rows

let theme =
  In.form @@ fun fields req ->
  let value name = Option.value ~default:"" (List.assoc_opt name fields) in
  let%lwt () =
    Dream.set_session_field req "theme"
      (Theme.to_string @@ Theme.of_string @@ value "theme")
  in
  Out.to_path
    (Option.value ~default:(Path.link Path.home ()) (Path.local (value "back")))
    () req

let stylesheet =
  In.param Path.stylesheet @@ fun file _ ->
  if file = Page.Stylesheet.file then
    Dream.respond
      ~headers:[ ("Content-Type", "text/css; charset=utf-8"); immutable ]
      Page.Stylesheet.css
  else Dream.empty `Not_Found

let static =
  In.param Path.static @@ fun file _ ->
  Option.fold ~none:(Dream.empty `Not_Found)
    ~some:(Dream.respond ~headers:(immutable :: Dream.mime_lookup file))
    (List.assoc_opt file Static.files)

let health req =
  match%lwt sql req (fun ctx -> Persistence.Sqlite3.Sql.ping ctx.db) with
  | Ok () -> Dream.respond "ok"
  | Error e ->
      Dream.error (fun log ->
          log ~request:req "health: %s" (Core_error.to_string e));
      Dream.empty `Service_Unavailable
