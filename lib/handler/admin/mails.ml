open Persistence.Sqlite3
open Common
module Service = Core.Mails.Make (Context) (Stores)

let edit available = Wire.Mail.edit (Core.Mails.ids available)

let blank =
  Domain.Mail.Col (Proof.Lists.make Wire.Mail.blank [ Domain.Mail.Invite ])

let framed handler req =
  let%lwt res = handler req in
  let name, value =
    Headers.security [ ("style-src", [ "'self'"; "'unsafe-inline'" ]) ]
  in
  Dream.set_header res name value;
  Lwt.return res

let list =
  In.admin @@ fun access ->
  In.unit
  @@ pipe Result.ok (fun ctx () -> Service.list ctx ~access)
  @@ Out.html Page.Admin.Mails.list

let new_ =
  In.admin @@ fun access ->
  In.unit
  @@ pipe Result.ok (fun ctx () -> Service.drafting ctx ~access)
  @@ Out.html (fun (available, grouped) ->
      Page.Admin.Mails.create ~available ~grouped blank
        (Entry.of_values (Wire.Mail.encode "" blank)))

let changed page change fields req =
  match Wire.Mail.draft fields with
  | Error errors -> respond req (Invalid errors)
  | Ok tree ->
      let tree = Option.value ~default:tree (Domain.Mail.edit change tree) in
      let subject =
        Entry.value (Entry.of_values fields)
          (Wire.Mail.Model.name Domain.Mail.Subject)
      in
      render req (page tree (Entry.of_values (Wire.Mail.encode subject tree)))

let invalid page fields errors _ =
  Lwt.return_ok
    (page
       (Result.value ~default:blank (Wire.Mail.draft fields))
       (Entry.invalid fields errors))

let create =
  In.admin @@ fun access ->
  In.language @@ fun language ->
  In.form
  @@ In.load (Service.drafting ~access)
  @@ fun (available, grouped) fields req ->
  let page = Page.Admin.Mails.create ~available ~grouped in
  match edit available fields with
  | Error errors -> respond req (Invalid errors)
  | Ok (Some change) -> changed page change fields req
  | Ok None ->
      pipe ~invalid:(invalid page) (Wire.Mail.parse language)
        (Service.create ~access)
        (Out.to_route ~notice:(fun l -> l.notice.mail_added) Path.admin_mail)
        fields req

let load (s : session) access id ctx =
  let open Lwt_result.Syntax in
  let* v = Service.get ctx ~access id in
  let+ recipient =
    match s.user.profile.email with
    | None -> Lwt_result.return None
    | Some email ->
        Lwt_result.map Option.some
          (Service.recipient ctx (s.user, email, s.link))
  in
  (v, recipient)

let page config req ((v : Core.Mails.view), recipient) =
  Page.Admin.Mails.view v
    ~preview:
      (Option.map
         (Mail.compose config (lang req) v.letter ~image:(Mail.image_url config)
            ~fetched:[])
         recipient)

let show config =
  framed @@ In.session
  @@ fun s ->
  In.admin @@ fun access ->
  In.param Path.admin_mail @@ fun id ->
  In.language @@ fun language ->
  In.unit
  @@ In.load (load s access id)
  @@ fun ((v, _) as loaded) () req ->
  let tree = Wire.Mail.editing language v.letter.mail in
  render req
    (page config req loaded tree
       (Entry.of_values
          (Wire.Mail.encode
             (Domain.Text.local language v.letter.mail.subject)
             tree)))

let update config =
  framed @@ In.session
  @@ fun s ->
  In.admin @@ fun access ->
  In.param Path.admin_mail @@ fun id ->
  In.language @@ fun language ->
  In.form
  @@ In.load (load s access id)
  @@ fun ((v, _) as loaded) fields req ->
  let view = page config req loaded in
  match edit v.letter.available fields with
  | Error errors -> respond req (Invalid errors)
  | Ok (Some change) -> changed view change fields req
  | Ok None ->
      pipe ~invalid:(invalid view) (Wire.Mail.parse language)
        (fun ctx m -> Service.update ctx ~access language id m)
        (Out.to_path
           ~notice:(fun l -> l.notice.saved)
           (Path.link Path.admin_mail id))
        fields req

let delete =
  In.admin @@ fun access ->
  In.param Path.admin_mail_delete @@ fun id ->
  In.form
  @@ pipe (fun _ -> Ok id) (Service.delete ~access)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.mail_deleted)
       (Path.link Path.admin_mails ())

let hook =
  In.admin @@ fun access ->
  In.param Path.admin_mail_hook @@ fun id ->
  In.form
  @@ pipe Wire.Mail.decode_hook (fun ctx h -> Service.hook ctx ~access h id)
  @@ Out.to_path
       ~notice:(fun l -> l.notice.saved)
       (Path.link Path.admin_mail id)

let sending =
  In.admin @@ fun access ->
  In.param Path.admin_mail_send @@ fun id ->
  In.query
  @@ pipe Wire.Mail.decode_audience (fun ctx audience ->
      Service.sending ctx ~access id audience)
  @@ Out.html Page.Admin.Mails.send

let send config =
  In.admin @@ fun access ->
  In.param Path.admin_mail_send @@ fun id ->
  In.form
  @@ pipe Wire.Mail.guests (fun ctx chosen ->
      Service.address ctx ~access id chosen)
  @@ fun (s : Core.Mails.addressed) req ->
  Lwt.async (fun () ->
      let%lwt fetched = Mail.fetch_photos config s.letter in
      Lwt_list.iter_s
        (fun r -> Lwt.map ignore (Mail.send config req ~fetched s.letter r))
        s.recipients);
  List.iter (Out.notice req)
    [
      Some (fun l -> l.notice.mail_sending ~count:(List.length s.recipients));
      Out.skipped (fun l -> l.notice.no_address) s.unaddressed;
      Out.skipped (fun l -> l.notice.no_link) s.unlinked;
    ];
  Out.to_path (Path.link Path.admin_mail_send id) () req
