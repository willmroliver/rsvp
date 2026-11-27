open Common

let home = Out.static Page.Home.view

let theme =
  In.form @@ fun fields req ->
  let value name = Option.value ~default:"" (List.assoc_opt name fields) in
  let%lwt () =
    Dream.set_session_field req "theme"
      (Theme.to_string @@ Theme.of_string @@ value "theme")
  in
  Out.redirect_to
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
