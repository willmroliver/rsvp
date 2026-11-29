open Common
module Stores = Persistence.Sqlite3.Stores
module Service = Core.Rsvp.Make (Context) (Stores)
module W = Wire

let load link ctx = Service.load ctx link

let rows (v : Core.Rsvp.view) =
  List.concat_map Platform.Proof.Lists.to_list v.events

let version (v : Core.Rsvp.view) = W.Event.version (rows v) v.answers

let prefill (v : Core.Rsvp.view) =
  Entry.of_values
    ((W.Event.version_name, version v)
    :: W.Event.encode_responses (rows v) v.answers)

let decode (v : Core.Rsvp.view) = W.Event.posted (rows v) ~current:(version v)

let get =
  In.session @@ fun { link; _ } ->
  In.unit
  @@ pipe Result.ok (fun ctx () -> load link ctx)
  @@ Out.html (fun v -> Page.Rsvp.view v (prefill v))

let post =
  In.session @@ fun { link; _ } ->
  In.form
  @@ In.load (load link)
  @@ fun v ->
  pipe ~invalid:(Invalid.page (Page.Rsvp.view v)) (decode v) Service.submit
  @@ fun outcome ->
  Out.to_path
    ~notice:
      (match outcome with
      | Sent -> "Thank you, your RSVP is in"
      | Outdated ->
          "Someone in your household updated your RSVP while you were \
           replying, so nothing was saved. Here's the latest; please check it \
           and send again.")
    (Path.link Path.rsvp ()) ()
