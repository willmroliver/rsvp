open Persistence.Sqlite3
open Common
module Service = Core.Profile.Make (Context) (Stores)

let load link ctx = Service.get ctx link
let page = Path.link Path.profile ()

let show =
  In.session @@ fun { link; _ } ->
  In.unit
  @@ pipe Result.ok (fun ctx () -> load link ctx)
  @@ Out.html (Page.Profile.view Viewing)

let update =
  In.session @@ fun { link; _ } ->
  In.param Path.profile_user @@ fun id ->
  In.form @@ In.load Service.questions
  @@ fun questions ->
  pipe
    ~invalid:
      (Invalid.load (load link) (fun h s ->
           Page.Profile.view (Open (User id, s)) h))
    (Wire.Form.Answer.profile id questions)
    (fun ctx user -> Service.update ctx link id user)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.saved)
       (Path.with_fragment
          ("user-" ^ string_of_int (Domain.User.id_to_int id))
          page)

let readdress =
  In.session @@ fun { link; _ } ->
  In.form
  @@ pipe
       ~invalid:
         (Invalid.load (load link) (fun h s ->
              Page.Profile.view (Open (Address, s)) h))
       Wire.Address.decode
       (fun ctx address -> Service.update_address ctx link address)
  @@ Out.to_path ~notice:(fun l -> l.notice.saved) page
