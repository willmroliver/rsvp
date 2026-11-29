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

let decode (v : Core.Responses.view) = W.Event.posted (rows v) ~current:(version v)

let get =
  In.session @@ fun { link; _ } ->
  In.unit
  @@ pipe Result.ok (fun ctx () -> load link ctx)
  @@ Out.html (fun v -> Page.Responses.view v (prefill v))

let post =
  In.session @@ fun { link; _ } ->
  In.form
  @@ In.load (load link)
  @@ fun v ->
  pipe ~invalid:(Invalid.page (Page.Responses.view v)) (decode v) Service.update
  @@ fun outcome ->
  Out.to_path
    ~notice:
      (match outcome with
      | Sent -> "Thank you, your RSVP is in"
      | Outdated ->
          "Someone in your household updated your RSVP while you were \
           replying, so nothing was saved. Here's the latest; please check it \
           and send again.")
    (Path.link Path.responses ()) ()
