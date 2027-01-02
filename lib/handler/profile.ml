open Persistence.Sqlite3
open Common
module Service = Core.Profile.Make (Context) (Stores)

let load link ctx = Service.get ctx link
let back = Path.link Path.profile ()

let show =
  In.session @@ fun { link; _ } ->
  In.unit
  @@ pipe Result.ok (fun ctx () -> load link ctx)
  @@ Out.html (Page.Profile.view Viewing)

let update =
  In.session @@ fun { link; user = me; _ } ->
  In.param Path.profile_user @@ fun id ->
  match Domain.Auth.user link id with
  | None -> not_found
  | Some current ->
      In.form @@ In.load Service.questions
      @@ fun questions ->
      pipe
        ~invalid:
          (Invalid.load (load link) (fun h s ->
               Page.Profile.view (Open (User id, s)) h))
        (Wire.Form.Answer.changes
           (Domain.User.editable ~editor:me.id current)
           id questions)
        (fun ctx edit -> Service.update ctx link ~editor:me.id id edit)
      @@ Out.to_path
           ~notice:(fun l -> l.notice.saved)
           (Path.with_fragment (Page.Part.User.anchor id) back)

let update_address =
  In.session @@ fun { link; _ } ->
  In.form
  @@ pipe
       ~invalid:
         (Invalid.load (load link) (fun h s ->
              Page.Profile.view (Open (Address, s)) h))
       Wire.Address.decode
       (fun ctx address -> Service.update_address ctx link address)
  @@ Out.to_path ~notice:(fun l -> l.notice.saved) back
