open Common
module Service = Core.Mails.Make (Context) (Persistence.Sqlite3.Stores)

let compose (config : Config.t) l (letter : Core.Mails.letter) ~image ~fetched
    (r : Core.Mails.recipient) =
  Page.Mail.compose l ~origin:config.origin ~now:(Unix.gettimeofday ())
    ~url:(fun path -> sign_in config ?path r.link.id)
    ~image ~available:letter.available ~fetched r letter.mail

let resized (config : Config.t) size p =
  Platform.Cloudflare.Images.path ~format:"jpeg" config.images
    (Domain.Photo.edge size) (Page.Part.Photo.file p)

let image_url (config : Config.t) p =
  Uri.to_string (Path.absolute config.origin (resized config Page.Mail.size p))

let fetch (config : Config.t) (disposition, size, (p : _ Domain.Photo.t)) =
  let%lwt got =
    match config.images with
    | Direct ->
        Lwt.map
          (Result.map_error Core_error.to_string)
          (Platform.Files.get ~bucket:config.files
             (fst (Wire.Photo.stored (Wire.Photo.file p))))
    | Transformed ->
        Platform.Http.Client.get
          (Path.absolute config.origin (resized config size p))
  in
  match got with
  | Ok content -> Lwt.return_some (disposition, p, content)
  | Error e ->
      Dream.log "photo %d not attached: %s" (Domain.Photo.Id.to_int p.id) e;
      Lwt.return_none

let fetch_photos (config : Config.t) (letter : Core.Mails.letter) =
  Lwt_list.filter_map_s (fetch config)
    (List.filter_map
       (fun node ->
         match node with
         | Domain.Mail.Photo (Inline, id) ->
             Option.map
               (fun p ->
                 (Platform.Mail.Inline (Page.Mail.cid p), Page.Mail.size, p))
               (Core.Mails.photo letter.available id)
         | Photo (Attached, id) ->
             Option.map
               (fun p -> (Platform.Mail.Attached, Page.Mail.attached, p))
               (Core.Mails.photo letter.available id)
         | Divider | Text _ | Header _ | Event _ | Form _ | Album _ | Invite
         | Replies | Row _ | Col _ ->
             None)
       (Domain.Mail.nodes letter.mail.content))

let deliver (config : Config.t) m =
  match config.mail with
  | Some mail -> Platform.Cloudflare.Email.send mail m
  | None ->
      Platform.Mail.log m;
      Lwt.return_ok ()

let send (config : Config.t) req ~fetched (letter : Core.Mails.letter)
    (r : Core.Mails.recipient) =
  let mail = Domain.Mail.Id.to_int letter.mail.id in
  let user = Domain.User.Id.to_int r.user.id in
  let m =
    compose config
      (Lang.get r.user.profile.language)
      letter
      ~image:(fun p -> "cid:" ^ Page.Mail.cid p)
      ~fetched r
  in
  match%lwt deliver config m with
  | Ok () ->
      let%lwt recorded = sql req (fun ctx -> Service.record ctx letter r) in
      Result.iter_error
        (fun e ->
          Dream.log "mail %d to user %d sent, not recorded: %s" mail user
            (Core_error.to_string e))
        recorded;
      Lwt.return_ok ()
  | Error reason ->
      Dream.log "mail %d to user %d not sent: %s" mail user reason;
      Lwt.return_error r.user
