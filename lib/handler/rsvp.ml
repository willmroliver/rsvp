open Common
module Service = Core.Rsvp.Make (Context) (Persistence.Sqlite3.Db.Rsvp)
module W = Wire

let load ctx = Service.load ctx placeholder_household
let version (v : Core.Rsvp.view) = W.Rsvp.version v.responses v.answers

let prefill (v : Core.Rsvp.view) =
  Entry.of_values
    ((W.Rsvp.version_name, version v) :: W.Rsvp.encode v.responses v.answers)

let decode (v : Core.Rsvp.view) =
  W.Rsvp.posted v.household v.forms ~current:(version v)

let get =
  In.unit
  @@ pipe Result.ok (fun ctx () -> load ctx)
  @@ Out.html (fun v -> Page.Rsvp.view v (prefill v))

let post =
  In.form @@ In.load load
  @@ fun v ->
  pipe
    ~invalid:(Invalid.page (Page.Rsvp.view v))
    (decode v)
    (fun ctx s -> Service.submit ctx v s)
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
