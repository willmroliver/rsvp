module Wire_error = Encoding.Error
module Core_error = Port.Error
module Entry = Platform.Ui.Entry
module Theme = Page.Common.Theme

type error =
  | Invalid of Wire_error.errors
  | Failed of Core_error.t
  | Rejected of string
  | Stale
  | Signed_out
  | Unidentified
  | Unverified
  | Forbidden

module Context = Persistence.Sqlite3.Migrate.Context

let theme req =
  Option.fold ~none:Theme.Default ~some:Theme.of_string
    (Dream.session_field req "theme")

type link = Domain.Auth.(id link)

let link : link Dream.field = Dream.new_field ~name:"link" ()

type session = (link, Domain.User.t, Domain.Auth.proof) Platform.Auth.Session.t

let session : session Dream.field = Dream.new_field ~name:"session" ()
let maps : string Dream.field = Dream.new_field ~name:"maps" ()

let images : Platform.Cloudflare.Images.delivery Dream.field =
  Dream.new_field ~name:"images" ()

type 'id purpose = { name : string; to_int : 'id -> int; of_int : int -> 'id }

let token (config : Config.t) purpose id =
  Platform.Auth.Signed.encode ~secret:config.secret ~purpose:purpose.name
    (purpose.to_int id)

let of_token (config : Config.t) purpose token =
  Platform.Auth.Signed.decode ~secret:config.secret ~purpose:purpose.name token
  |> Option.map purpose.of_int

let auth_link =
  {
    name = "auth-link";
    to_int = Domain.Auth.Id.to_int;
    of_int = Domain.Auth.Id.of_int;
  }

let sign_in (config : Config.t) ?path id =
  let link =
    Path.absolute config.origin
      (Path.link Path.auth (token config auth_link id))
  in
  Uri.to_string
    (Option.fold ~none:link
       ~some:(fun p ->
         Uri.add_query_param' link (Wire.Auth.destination, Path.to_string p))
       path)

let calendar_user =
  {
    name = "calendar-user";
    to_int = Domain.User.Id.to_int;
    of_int = Domain.User.Id.of_int;
  }

let calendar (config : Config.t) id language =
  Uri.to_string
    (Uri.with_query'
       (Uri.with_scheme
          (Path.absolute config.origin
             (Path.link Path.calendar (token config calendar_user id)))
          (Some "webcal"))
       [ (Page.Layout.language, Language.tag language) ])

let lang req =
  [
    Option.bind (Dream.session_field req Page.Layout.language) Language.of_tag;
    Option.bind
      (Dream.header req "Accept-Language")
      (Platform.Http.Accept.language Language.tag Language.all);
  ]
  |> List.find_map Fun.id
  |> Option.fold ~none:Lang.en_gb ~some:Lang.get

let context req : Page.Common.Context.t =
  {
    csrf = Dream.csrf_token req;
    path = Path.of_target (Dream.target req);
    theme = theme req;
    stylesheet = Headers.stylesheet;
    notices = List.map snd (Dream.flash_messages req);
    user =
      Option.map
        (fun (s : _ Platform.Auth.Session.t) -> s.user)
        (Dream.field req session);
    lang = lang req;
    maps = Dream.field req maps;
    images =
      Option.value ~default:Platform.Cloudflare.Images.Direct
        (Dream.field req images);
  }

let render ?status req page =
  Dream.html ?status ~headers:[ Headers.preload ]
    (Format.asprintf "%a" (Tyxml.Html.pp ()) (page (context req)))

let respond req = function
  | Invalid es ->
      Dream.log "invalid request: %s" (Wire_error.errors_to_string es);
      render ~status:`Bad_Request req (Page.Error.view Bad_request)
  | Rejected reason ->
      Dream.log "rejected request: %s" reason;
      render ~status:`Bad_Request req (Page.Error.view Bad_request)
  | Stale ->
      let back =
        Dream.header req "Referer"
        |> Option.map (fun r -> Uri.path (Uri.of_string r))
        |> Fun.flip Option.bind Path.local
        |> Option.value ~default:(Path.link Path.home ())
      in
      Dream.add_flash_message req "notice" (lang req).notice.expired;
      Dream.redirect req (Path.to_string back)
  | Signed_out -> render ~status:`Forbidden req (Page.Error.view Signed_out)
  | Unidentified ->
      Dream.redirect req (Path.to_string (Path.link Path.choose ()))
  | Unverified ->
      Dream.redirect req (Path.to_string (Path.link Path.passkey ()))
  | Forbidden -> render ~status:`Forbidden req (Page.Error.view Forbidden)
  | Failed Not_found ->
      render ~status:`Not_Found req (Page.Error.view Not_found)
  | Failed (Conflict reason) ->
      Dream.log "conflict: %s" reason;
      render ~status:`Conflict req (Page.Error.view Conflict)
  | Failed (Backend reason) ->
      Dream.error (fun log -> log ~request:req "backend: %s" reason);
      render ~status:`Internal_Server_Error req (Page.Error.view Server_error)

let not_found req = respond req (Failed Not_found)

type 'i pipeline = 'i -> Dream.handler

let sql req f =
  Dream.sql req (fun db -> f (Persistence.Sqlite3.Migrate.context db))

let set_destination req path =
  Dream.set_session_field req Wire.Auth.destination (Path.to_string path)

let remember req =
  match (Dream.method_ req, Path.local (Dream.target req)) with
  | `GET, Some path -> set_destination req path
  | _ -> Lwt.return_unit

let admin_id : Domain.User.admin Dream.field = Dream.new_field ~name:"admin" ()

let admin ?(passkeys : Webauthn.t option) inner req =
  match (Dream.field req session, Dream.field req link) with
  | Some s, _ -> (
      match (Domain.User.admin s.user, s.proof, passkeys) with
      | Some _, (Link | Email), Some _ -> respond req Unverified
      | Some a, _, _ ->
          Dream.set_field req admin_id a;
          inner req
      | None, _, _ -> respond req Forbidden)
  | None, Some _ ->
      let%lwt () = remember req in
      respond req Unidentified
  | None, None ->
      let%lwt () = remember req in
      respond req Signed_out

module In = struct
  let source get (pipeline : _ pipeline) req =
    match%lwt get req with Ok i -> pipeline i req | Error e -> respond req e

  let unit pipeline = pipeline ()

  let query pipeline =
    source (fun req -> Lwt.return_ok (Dream.all_queries req)) pipeline

  let submitted read pipeline =
    source
      (fun req ->
        match%lwt read req with
        | `Ok fields -> Lwt.return_ok fields
        | `Expired _ | `Wrong_session _ | `Invalid_token _ ->
            Lwt.return_error Stale
        | `Missing_token _ -> Lwt.return_error (Rejected "csrf token missing")
        | `Many_tokens _ -> Lwt.return_error (Rejected "several csrf tokens")
        | `Wrong_content_type -> Lwt.return_error (Rejected "not a form"))
      pipeline

  let form pipeline = submitted (fun req -> Dream.form req) pipeline
  let multipart pipeline = submitted (fun req -> Dream.multipart req) pipeline

  let param route pipeline =
    source
      (fun req ->
        Path.parse route (Dream.param req)
        |> Option.to_result ~none:(Failed Not_found)
        |> Lwt.return)
      pipeline

  let session pipeline =
    source
      (fun req ->
        match (Dream.field req session, Dream.field req link) with
        | Some s, _ -> Lwt.return_ok s
        | None, Some _ ->
            let%lwt () = remember req in
            Lwt.return_error Unidentified
        | None, None ->
            let%lwt () = remember req in
            Lwt.return_error Signed_out)
      pipeline

  let admin pipeline =
    source
      (fun req ->
        Lwt.return (Option.to_result ~none:Forbidden (Dream.field req admin_id)))
      pipeline

  let language pipeline =
    source (fun req -> Lwt.return_ok (lang req).language) pipeline

  let link pipeline =
    source
      (fun req ->
        match Dream.field req link with
        | Some l -> Lwt.return_ok l
        | None ->
            let%lwt () = remember req in
            Lwt.return_error Signed_out)
      pipeline

  let load f continue input req =
    match%lwt sql req f with
    | Ok v -> continue v input req
    | Error e -> respond req (Failed e)
end

let paged q = Encoding.Listing.read ~lim:Page.Part.Photo.size q

module Invalid = struct
  let page page fields errors _ =
    Lwt.return_ok (page (Entry.invalid fields errors))

  let load load page fields errors ctx =
    load ctx |> Lwt_result.map (fun v -> page v (Entry.invalid fields errors))
end

module Out = struct
  let html page r req = render req (page r)
  let static page req = render req page

  let notice req =
    Option.iter (fun say ->
        Dream.add_flash_message req "notice" (say (lang req)))

  let redirect ?notice:n to_path r req =
    notice req n;
    Dream.redirect req (Path.to_string (to_path r))

  let to_route ?notice route = redirect ?notice (Path.link route)
  let to_path ?notice path = redirect ?notice (Fun.const path)

  let skipped say users =
    Option.map
      (fun users (l : Lang.t) ->
        say l ~names:(Page.Record.Household.names users))
      (Proof.Lists.of_list users)
end

let pipe ?invalid decode core out : _ pipeline =
 fun input req ->
  let step f ok =
    match%lwt sql req f with Ok v -> ok v | Error e -> respond req (Failed e)
  in
  match (decode input, invalid) with
  | Ok v, _ -> step (fun ctx -> core ctx v) (fun r -> out r req)
  | Error errors, Some page ->
      step (page input errors) (render ~status:`Bad_Request req)
  | Error errors, None -> respond req (Invalid errors)
