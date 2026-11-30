open Common
module Stores = Persistence.Sqlite3.Stores
module Service = Core.Responses.Make (Context) (Stores)
module W = Wire

let load link ctx = Service.get ctx link

let rows (v : Core.Responses.view) =
  List.concat_map Platform.Proof.Lists.to_list v.events

let version (v : Core.Responses.view) = W.Event.version (rows v) v.answers

let prefill (v : Core.Responses.view) =
  Entry.of_values
    ((W.Event.version_name, version v)
    :: W.Event.encode_responses (rows v) v.answers)

let decode (v : Core.Responses.view) =
  W.Event.posted (rows v) ~current:(version v)

let get (config : Config.t) =
  In.session @@ fun { link; _ } ->
  In.unit
  @@ pipe Result.ok (fun ctx () -> load link ctx)
  @@ Out.html (fun v -> Page.Responses.view config.maps v (prefill v))

let confirm (config : Config.t) (s : session) ~notice route req =
  Out.notice req (Some notice);
  let unsent reason =
    Dream.log "rsvp for user %d not emailed: %s"
      (Domain.User.id_to_int s.user.id)
      reason;
    Out.notice req (Some (fun l -> l.notice.rsvp_unsent));
    Lwt.return_unit
  in
  let%lwt () =
    match s.user.email with
    | None -> Lwt.return_unit
    | Some email -> (
        match%lwt
          sql req (fun ctx ->
              let open Lwt_result.Syntax in
              let* v = load s.link ctx in
              let+ rows = Service.of_user ctx s.user in
              (v, rows))
        with
        | Error e -> unsent (Core_error.to_string e)
        | Ok (v, rows) -> (
            match%lwt
              Platform.Mail.send config.mail
                (Page.Mail.rsvp (Lang.get s.user.language)
                   ~url:(sign_in config s.link.id) ~origin:config.origin
                   ~now:(Unix.gettimeofday ()) s.user email v
                   (Domain.Event.calendar rows))
            with
            | Ok () -> Lwt.return_unit
            | Error reason -> unsent reason))
  in
  Out.to_route route () req

let post (config : Config.t) =
  In.session @@ fun s ->
  In.form
  @@ In.load (load s.link)
  @@ fun v ->
  pipe
    ~invalid:(Invalid.page (Page.Responses.view config.maps v))
    (decode v) Service.update
  @@ function
  | Sent ->
      confirm config s ~notice:(fun l -> l.notice.rsvp_sent) Path.responses
  | Outdated ->
      Out.to_route ~notice:(fun l -> l.notice.rsvp_outdated) Path.responses ()
