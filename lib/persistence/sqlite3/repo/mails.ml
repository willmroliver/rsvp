open Sql
module D = Domain
module Lists = Proof.Lists

type db = Caqti_lwt.connection

let rec traverse f = function
  | D.Mail.Divider -> Lwt_result.return D.Mail.Divider
  | Text t -> Lwt_result.map (fun t -> D.Mail.Text t) (f t)
  | Header (level, t) ->
      Lwt_result.map (fun t -> D.Mail.Header (level, t)) (f t)
  | Event e -> Lwt_result.return (D.Mail.Event e)
  | Form f -> Lwt_result.return (D.Mail.Form f)
  | Photo p -> Lwt_result.return (D.Mail.Photo p)
  | Attachment p -> Lwt_result.return (D.Mail.Attachment p)
  | Album a -> Lwt_result.return (D.Mail.Album a)
  | Invite -> Lwt_result.return D.Mail.Invite
  | Replies -> Lwt_result.return D.Mail.Replies
  | Row l -> Lwt_result.map (fun l -> D.Mail.Row l) (children f l)
  | Col l -> Lwt_result.map (fun l -> D.Mail.Col l) (children f l)

and children f (l : _ Lists.non_empty) =
  let* head = traverse f l.head in
  let* tail = map (traverse f) l.tail in
  Lwt_result.return (Lists.make head tail)

let assemble ~db rows =
  let* texts =
    Texts.of_ids ~db
      (List.concat_map
         (fun (_, heading, body) -> heading :: D.Mail.texts body)
         rows)
  in
  let found t =
    Lwt.return (corrupt (Texts.find texts (D.Localised.id_to_int t)))
  in
  map
    (fun (id, heading, body) ->
      let* subject = found heading in
      let* content =
        traverse
          (fun t ->
            Lwt_result.map
              (fun text -> ({ id = t; text } : (_, _) D.Localised.text))
              (found t))
          body
      in
      Lwt_result.return ({ id; subject; content } : (_, _) D.Mail.t))
    rows

let list ~db = Lwt_result.bind (Mail.list ~db) (assemble ~db)

let get ~db m =
  let* row = Mail.get ~db m in
  let* mails = assemble ~db [ row ] in
  Lwt.return (Option.to_result ~none:Error.Not_found (List.nth_opt mails 0))

let references ~db m body =
  let* () = Mail_text.replace ~db m (D.Mail.texts body) in
  let* () = Mail_event.replace ~db m (D.Mail.events body) in
  let* () = Mail_form.replace ~db m (D.Mail.forms body) in
  let* () = Mail_photo.replace ~db m (D.Mail.photos body) in
  Mail_album.replace ~db m (D.Mail.albums body)

let insert ~db (m : (D.Mail.draft, unit) D.Mail.t) =
  transaction db (fun () ->
      let* subject = Texts.insert ~db m.subject in
      let* content =
        traverse
          (fun (t : (unit, _) D.Localised.text) -> Texts.insert ~db t.text)
          m.content
      in
      let* id = Mail.insert ~db subject content in
      let* () = references ~db id content in
      Lwt_result.return id)

let update ~db (m : (D.Mail.id, D.Localised.id option) D.Mail.t) =
  transaction db (fun () ->
      let* _, subject, stored = Mail.get ~db m.id in
      let kept = D.Mail.texts stored in
      let* () = Texts.update ~db { id = subject; text = m.subject } in
      let* content =
        traverse
          (fun (t : (D.Localised.id option, _) D.Localised.text) ->
            match
              Option.bind t.id (fun id -> List.find_opt (( = ) id) kept)
            with
            | Some id ->
                Lwt_result.map
                  (fun () -> id)
                  (Texts.update ~db { id; text = t.text })
            | None -> Texts.insert ~db t.text)
          m.content
      in
      let* () = Mail.update ~db m.id subject content in
      let* () = references ~db m.id content in
      Texts.delete_unused ~db)

let delete ~db m =
  transaction db (fun () ->
      let* () = Mail.delete ~db m in
      Texts.delete_unused ~db)
