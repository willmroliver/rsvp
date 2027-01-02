open Common

let home (config : Config.t) =
  In.session @@ fun s ->
  In.unit
  @@ pipe Result.ok (fun ctx () -> Responses.Service.of_user ctx s.user.id)
  @@ fun rows ->
  match Domain.Welcome.start s.user rows with
  | Some _ -> Out.to_route Path.welcome ()
  | None ->
      let now = Unix.gmtime (Unix.gettimeofday ()) in
      let countdown =
        Result.fold ~error:(Fun.const None)
          ~ok:(fun today -> Domain.Event.countdown ~today rows)
          (Domain.Calendar.make_date ~year:(now.tm_year + 1900)
             ~month:(now.tm_mon + 1) ~day:now.tm_mday)
      in
      Out.html (Page.Home.view (calendar config s.user.id) countdown) rows

let switch field parse encode save =
  In.form @@ fun fields req ->
  let value name = Option.value ~default:"" (List.assoc_opt name fields) in
  let chosen = parse (value field) in
  let%lwt () = Dream.set_session_field req field (encode chosen) in
  save chosen
    (Out.to_path
       (Option.value ~default:(Path.link Path.home ())
          (Path.local (value Encoding.Field.back)))
       ())
    req

let theme =
  switch Page.Layout.theme Theme.of_string Theme.to_string (fun _ back -> back)

let language =
  switch Page.Layout.language
    (fun v -> Option.value ~default:Language.En_gb (Language.of_tag v))
    Language.tag
    (fun language back req ->
      match Dream.field req session with
      | Some s ->
          pipe Result.ok
            (fun ctx () -> Profile.Service.update_language ctx s.user language)
            (fun () -> back)
            () req
      | None -> back req)

let stylesheet =
  In.param Path.stylesheet @@ fun file _ ->
  if file = Page.Stylesheet.file then
    Dream.respond
      ~headers:
        [ ("Content-Type", "text/css; charset=utf-8"); Headers.immutable ]
      Page.Stylesheet.css
  else Dream.empty `Not_Found

let sprite =
  In.param Path.sprite @@ fun file _ ->
  if file = Platform.Ui.Icon.file then
    Dream.respond
      ~headers:(Headers.immutable :: Dream.mime_lookup file)
      Platform.Ui.Sprite.svg
  else Dream.empty `Not_Found

let serve cache file =
  Option.fold ~none:(Dream.empty `Not_Found)
    ~some:(Dream.respond ~headers:(cache :: Dream.mime_lookup file))
    (List.assoc_opt file Static.files)

let static = In.param Path.static @@ fun file _ -> serve Headers.immutable file
let mail_signature _ = serve Headers.daily Page.Mail.signature

let favicon req =
  Dream.redirect req
    (Path.to_string (Path.link Path.static Page.Layout.favicon))

let health req =
  match%lwt sql req (fun ctx -> Persistence.Sqlite3.Sql.ping ctx.db) with
  | Ok () -> Dream.respond "ok"
  | Error e ->
      Dream.error (fun log ->
          log ~request:req "health: %s" (Core_error.to_string e));
      Dream.empty `Service_Unavailable

let ics (config : Config.t) lang events =
  Dream.respond
    ~headers:[ ("Content-Type", Page.Calendar.media ^ "; charset=utf-8") ]
    (Page.Calendar.file lang Page.Calendar.london ~origin:config.origin
       ~now:(Unix.gettimeofday ()) events)

let calendar (config : Config.t) req =
  let lang =
    Option.bind (Dream.query req Page.Layout.language) Language.of_tag
    |> Option.fold ~none:Lang.en_gb ~some:Lang.get
  in
  match
    Option.bind
      (Path.parse Path.calendar (Dream.param req))
      (of_token config calendar_user)
  with
  | None -> Dream.empty `Not_Found
  | Some id -> (
      match%lwt sql req (fun ctx -> Responses.Service.of_user ctx id) with
      | Ok rows -> ics config lang (Domain.Event.calendar rows)
      | Error Not_found -> Dream.empty `Not_Found
      | Error e ->
          Dream.error (fun log ->
              log ~request:req "calendar: %s" (Core_error.to_string e));
          Dream.empty `Internal_Server_Error)

let event_calendar (config : Config.t) =
  In.session @@ fun s ->
  In.param Path.event_calendar
  @@ pipe Result.ok (fun ctx id ->
      Lwt_result.bind (Responses.Service.of_user ctx s.user.id) (fun rows ->
          Lwt.return
            (Option.to_result ~none:Core_error.Not_found
               (List.find_opt
                  (fun (r : Domain.Event.user) -> r.event.id = id)
                  rows))))
  @@ fun r req -> ics config (lang req) [ r.event ]
