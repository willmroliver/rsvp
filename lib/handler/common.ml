module Wire_error = Wire.Strings.Common.Error
module Core_error = Core.Common.Error
module Record = Page.Common.Record
module Theme = Page.Common.Theme

type error =
  | Invalid of Wire_error.errors
  | Failed of Core_error.t
  | Rejected of string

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

let context req : Page.Common.Context.t =
  {
    csrf = Dream.csrf_token req;
    path = Path.of_target (Dream.target req);
    theme = theme req;
    stylesheet = Path.link Path.stylesheet Page.Stylesheet.file;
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
        | _ -> Lwt.return_error (Rejected "missing or stale csrf token"))
      pipeline

  let param route pipeline =
    source
      (fun req ->
        Path.parse route (Dream.param req)
        |> Option.to_result ~none:(Failed Not_found)
        |> Lwt.return)
      pipeline
end

module Invalid = struct
  let page page fields errors _ =
    Lwt.return_ok (page (Record.invalid fields errors))

  let load load page fields errors ctx =
    load ctx |> Lwt_result.map (fun v -> page v (Record.invalid fields errors))
end

module Out = struct
  let html page r req = render req (page r)
  let static page req = render req page

  let redirect route k req =
    Dream.redirect req (Path.to_string (Path.link route k))

  let redirect_to path _ req = Dream.redirect req (Path.to_string path)
end

let pipe ?invalid decode core out : _ pipeline =
 fun input req ->
  let step f ok =
    match%lwt Dream.sql req (fun db -> f (Context.make db)) with
    | Ok v -> ok v
    | Error e -> respond req (Failed e)
  in
  match (decode input, invalid) with
  | Ok v, _ -> step (fun ctx -> core ctx v) (fun r -> out r req)
  | Error errors, Some page ->
      step (page input errors) (render ~status:`Bad_Request req)
  | Error errors, None -> respond req (Invalid errors)
