open Persistence.Sqlite3
open Common
module W = Wire

module Service =
  Core.Profile.Make (Context) (Db.Household.Repo) (Db.Guest.Repo) (Db.Profile)

module Page = Page.Profile

let load ctx = Service.load ctx placeholder_household
let page = Path.link Path.profile ()

let show =
  In.unit
  @@ pipe Result.ok (fun ctx () -> load ctx)
  @@ Out.html (Page.view Viewing)

let update =
  In.param Path.profile_guest @@ fun id ->
  In.form @@ In.load Service.questions
  @@ fun questions ->
  pipe
    ~invalid:(Invalid.load load (fun h s -> Page.view (Open (Guest id, s)) h))
    (W.Rsvp.profile id questions)
    (fun ctx guest -> Service.update ctx placeholder_household id guest)
  @@ Out.to_path ~notice:"Saved"
       (Path.with_fragment
          ("guest-" ^ string_of_int (Domain.Guest.id_to_int id))
          page)

let readdress =
  In.form
  @@ pipe
       ~invalid:(Invalid.load load (fun h s -> Page.view (Open (Address, s)) h))
       W.Address.decode
       (fun ctx address -> Service.readdress ctx placeholder_household address)
  @@ Out.to_path ~notice:"Saved" page
