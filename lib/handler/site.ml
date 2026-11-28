open Common

let home =
  In.link @@ fun link ->
  In.unit
  @@ pipe Result.ok (fun ctx () -> Rsvp.load link ctx)
  @@ fun v ->
  if Domain.Welcome.due v.household v.responses then
    Out.to_route Path.welcome ()
  else Out.html Page.Home.view v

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
  In.param Path.stylesheet @@ fun file req ->
  if file = Page.Stylesheet.file then
    Dream.respond
      ~headers:
        [
          ("Content-Type", "text/css; charset=utf-8");
          ("Cache-Control", "public, max-age=31536000, immutable");
        ]
      Page.Stylesheet.css
  else not_found req
