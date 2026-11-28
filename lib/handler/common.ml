module Wire_error = Platform.Encoding.Error
module Core_error = Platform.Service.Error
module Entry = Platform.Ui.Entry
module Theme = Page.Common.Theme

type error =
  | Invalid of Wire_error.errors
  | Failed of Core_error.t
  | Rejected of string
  | Stale
  | Signed_out
  | Forbidden

module Context = struct
  type db = Caqti_lwt.connection

  type t = {
    db : db;
    log : 'a. ('a, Format.formatter, unit, unit) format4 -> 'a;
  }

  let make db = { db; log = Dream.log }
end

let theme req =
  Option.fold ~none:Theme.Default ~some:Theme.of_string
    (Dream.session_field req "theme")

type visitor = { link : Domain.Auth.id Domain.Auth.link; admin : bool }

let visitor : visitor Dream.field = Dream.new_field ~name:"visitor" ()
let cookie = "auth"
let purpose = "auth-link"

let secret =
  lazy (Platform.Auth.Secret.load (Persistence.Sqlite3.Migrate.uri ()))

let token id =
  Platform.Auth.Signed.encode ~secret:(Lazy.force secret) ~purpose
    (Domain.Auth.id_to_int id)

let link_of token =
  Platform.Auth.Signed.decode ~secret:(Lazy.force secret) ~purpose token
  |> Option.map (fun n -> Domain.Auth.Id n)

let origin req =
  match Sys.getenv_opt "ORIGIN" with
  | Some origin -> origin
  | None ->
      "http://" ^ Option.value ~default:"localhost" (Dream.header req "Host")

let context req : Page.Common.Context.t =
  {
    csrf = Dream.csrf_token req;
    path = Path.of_target (Dream.target req);
    theme = theme req;
    stylesheet = Path.link Path.stylesheet Page.Stylesheet.file;
    notices = List.map snd (Dream.flash_messages req);
    admin =
      Option.fold ~none:false ~some:(fun v -> v.admin) (Dream.field req visitor);
    sign_in =
      (fun id -> origin req ^ Path.to_string (Path.link Path.auth (token id)));
  }

let render ?status req page =
  Dream.html ?status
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
      Dream.add_flash_message req "notice"
        "That page had expired, so nothing was saved. Please try again.";
      Dream.redirect req (Path.to_string back)
  | Signed_out -> render ~status:`Forbidden req (Page.Error.view Signed_out)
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

let sql req f = Dream.sql req (fun db -> f (Context.make db))

let identify inner req =
  match
    Option.bind (Dream.cookie req cookie) (fun v ->
        Result.to_option (Wire.Auth.id_codec.decode v))
  with
  | None -> inner req
  | Some id ->
      let%lwt found =
        sql req (fun ctx ->
            let open Lwt_result.Syntax in
            let* link = Persistence.Sqlite3.Repo.Links.get ~db:ctx.db id in
            let+ h =
              Persistence.Sqlite3.Repo.Households.get ~db:ctx.db link.household
            in
            { link; admin = Domain.Auth.admin h link })
      in
      Result.iter
        (fun v -> if v.link.users <> [] then Dream.set_field req visitor v)
        found;
      inner req

let admin inner req =
  match Dream.field req visitor with
  | Some { admin = true; _ } -> inner req
  | Some _ -> respond req Forbidden
  | None -> respond req Signed_out

module In = struct
  let source get (pipeline : _ pipeline) req =
    match%lwt get req with Ok i -> pipeline i req | Error e -> respond req e

  let unit pipeline = pipeline ()

  let query pipeline =
    source (fun req -> Lwt.return_ok (Dream.all_queries req)) pipeline

  let form pipeline =
    source
      (fun req ->
        match%lwt Dream.form req with
        | `Ok fields -> Lwt.return_ok fields
        | `Expired _ | `Wrong_session _ | `Invalid_token _ ->
            Lwt.return_error Stale
        | `Missing_token _ -> Lwt.return_error (Rejected "csrf token missing")
        | `Many_tokens _ -> Lwt.return_error (Rejected "several csrf tokens")
        | `Wrong_content_type -> Lwt.return_error (Rejected "not a form"))
      pipeline

  let param route pipeline =
    source
      (fun req ->
        Path.parse route (Dream.param req)
        |> Option.to_result ~none:(Failed Not_found)
        |> Lwt.return)
      pipeline

  let link pipeline =
    source
      (fun req ->
        Lwt.return
          (match Dream.field req visitor with
          | Some v -> Ok v.link
          | None -> Error Signed_out))
      pipeline

  let load f continue input req =
    match%lwt sql req f with
    | Ok v -> continue v input req
    | Error e -> respond req (Failed e)
end

module Invalid = struct
  let page page fields errors _ =
    Lwt.return_ok (page (Entry.invalid fields errors))

  let load load page fields errors ctx =
    load ctx |> Lwt_result.map (fun v -> page v (Entry.invalid fields errors))
end

module Out = struct
  let html page r req = render req (page r)
  let static page req = render req page
  let notice req = Option.iter (Dream.add_flash_message req "notice")

  let redirect ?notice:n to_path r req =
    notice req n;
    Dream.redirect req (Path.to_string (to_path r))

  let to_route ?notice route = redirect ?notice (Path.link route)
  let to_path ?notice path = redirect ?notice (Fun.const path)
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
