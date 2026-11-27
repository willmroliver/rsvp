open Common
module Service = Core.Rsvp.Make (Context) (Persistence.Sqlite3.Db.Rsvp.Repo)

let placeholder_user = Domain.User.Id 1
let existing ctx = Service.find ctx placeholder_user
let view existing = Page.Rsvp.view ?existing

let get =
  In.unit
  @@ pipe Result.ok (fun ctx () -> existing ctx)
  @@ Out.html (fun existing ->
      view existing
        (Option.fold ~none:Record.blank ~some:Page.Model.Rsvp.filled existing))

let post =
  In.form
  @@ pipe ~invalid:(Invalid.load existing view) Wire.Strings.Rsvp.decode
       (fun ctx rsvp -> Service.submit ctx placeholder_user rsvp)
  @@ Out.redirect_to (Path.link Path.rsvp ())
