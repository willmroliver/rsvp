open Common
module Stores = Persistence.Sqlite3.Stores
module Service = Core.Welcome.Make (Context) (Stores)
module W = Wire

let load link ctx = Service.load ctx link

let version (v : Core.Welcome.view) =
  W.Rsvp.version v.rsvp.responses v.rsvp.answers

let prefill (v : Core.Welcome.view) =
  Entry.of_values
    (((W.Rsvp.version_name, version v) :: W.Rsvp.encode [] v.answers)
    @ W.Address.encode_optional v.rsvp.household.settings.address)

let due (v : Core.Welcome.view) =
  Domain.Welcome.due v.rsvp.household v.rsvp.responses

let get =
  In.link @@ fun link ->
  In.unit
  @@ pipe Result.ok (fun ctx () -> load link ctx)
  @@ fun v ->
  if due v then Out.html (fun () -> Page.Welcome.view v Greeting (prefill v)) ()
  else Out.to_route Path.rsvp ()

let out (v : Core.Welcome.view) fields = function
  | Domain.Welcome.Show step ->
      Out.html (Page.Welcome.view v step) (Entry.of_values fields)
  | Send Core.Rsvp.Sent ->
      Out.to_route ~notice:Page.Common.Site.thanks Path.home ()
  | Send Outdated ->
      Out.to_route
        ~notice:
          "Someone in your household replied while you were going through \
           this, so nothing was saved. Here's what they sent; change anything \
           you need to."
        Path.rsvp ()

let post =
  In.link @@ fun link ->
  In.form
  @@ In.load (load link)
  @@ fun v fields ->
  pipe
    ~invalid:
      (Invalid.page (fun entry ->
           Page.Welcome.view v (W.Welcome.step entry.values) entry))
    (W.Welcome.move v.rsvp.household v.rsvp.forms v.profile ~current:(version v))
    (fun ctx -> Service.move ctx link)
    (out v fields) fields
