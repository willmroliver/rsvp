open Common
module Service = Core.Responses.Make (Context) (Persistence.Sqlite3.Stores)
module Mails = Core.Mails.Make (Context) (Persistence.Sqlite3.Stores)

let load link ctx = Service.get ctx link

let version (v : Core.Responses.view) =
  Wire.Event.version v.event_users v.answers

let prefill (v : Core.Responses.view) =
  Entry.of_values
    ((Wire.Event.version_name, version v)
    :: Wire.Event.encode_responses v.event_users v.answers)

let decode (v : Core.Responses.view) =
  Wire.Event.posted v.event_users ~current:(version v)

let show =
  In.session @@ fun { link; _ } ->
  In.unit
  @@ pipe Result.ok (fun ctx () -> load link ctx)
  @@ Out.html (fun v -> Page.Responses.view v (prefill v))

let confirm (config : Config.t) (s : session) ~notice route req =
  Out.notice req (Some notice);
  let unsent () =
    Out.notice req (Some (fun l -> l.notice.rsvp_unsent));
    Lwt.return_unit
  in
  let%lwt () =
    match s.user.profile.email with
    | None -> Lwt.return_unit
    | Some email -> (
        match%lwt
          sql req (fun ctx ->
              let open Lwt_result.Syntax in
              let* letter = Mails.of_hook ctx Replied in
              let+ r = Mails.recipient ctx (s.user, email, s.link) in
              (letter, r))
        with
        | Error e ->
            Dream.log "rsvp for user %d not emailed: %s"
              (Domain.User.Id.to_int s.user.id)
              (Core_error.to_string e);
            unsent ()
        | Ok (letter, r) -> (
            let%lwt fetched = Mail.fetch_photos config letter in
            match%lwt Mail.send config req ~fetched letter r with
            | Ok () -> Lwt.return_unit
            | Error _ -> unsent ()))
  in
  Out.to_route route () req

let update (config : Config.t) =
  In.session @@ fun s ->
  In.form
  @@ In.load (load s.link)
  @@ fun v ->
  pipe ~invalid:(Invalid.page (Page.Responses.view v)) (decode v) Service.update
  @@ function
  | Sent ->
      confirm config s ~notice:(fun l -> l.notice.rsvp_sent) Path.responses
  | Outdated ->
      Out.to_route ~notice:(fun l -> l.notice.rsvp_outdated) Path.responses ()
