open Sql
module Lists = Proof.Lists

type db = Caqti_lwt.connection

let rec traverse f = function
  | Domain.Mail.Divider -> Lwt_result.return Domain.Mail.Divider
  | Text t -> Lwt_result.map (fun t -> Domain.Mail.Text t) (f t)
  | Header (level, t) ->
      Lwt_result.map (fun t -> Domain.Mail.Header (level, t)) (f t)
  | Event e -> Lwt_result.return (Domain.Mail.Event e)
  | Form f -> Lwt_result.return (Domain.Mail.Form f)
  | Photo (placement, p) -> Lwt_result.return (Domain.Mail.Photo (placement, p))
  | Album a -> Lwt_result.return (Domain.Mail.Album a)
  | Invite -> Lwt_result.return Domain.Mail.Invite
  | Replies -> Lwt_result.return Domain.Mail.Replies
  | Row l -> Lwt_result.map (fun l -> Domain.Mail.Row l) (children f l)
  | Col l -> Lwt_result.map (fun l -> Domain.Mail.Col l) (children f l)

and children f (l : _ Lists.non_empty) =
  let* head = traverse f l.head in
  let* tail = Port.all (traverse f) l.tail in
  Lwt_result.return (Lists.make head tail)

let assemble ~db rows =
  let* texts =
    Texts.of_ids ~db
      (List.concat_map
         (fun (_, heading, body) -> heading :: Domain.Mail.texts body)
         rows)
  in
  let found t =
    Lwt.return (corrupt (Texts.decode texts (Domain.Localised.Id.to_int t)))
  in
  Port.all
    (fun (id, heading, body) ->
      let* subject = found heading in
      let* content =
        traverse
          (fun t ->
            Lwt_result.map
              (fun text -> ({ id = t; text } : (_, _) Domain.Localised.text))
              (found t))
          body
      in
      Lwt_result.return ({ id; subject; content } : (_, _) Domain.Mail.t))
    rows

let list ~db = Lwt_result.bind (Mail.list ~db) (assemble ~db)

let get ~db m =
  let* row = Mail.get ~db m in
  let* mails = assemble ~db [ row ] in
  Lwt.return (Option.to_result ~none:Error.Not_found (List.nth_opt mails 0))

let references ~db m body =
  let mail = Domain.Mail.Id.to_int m in
  let* () =
    Table.Mail_text.(
      replace db table (mail_id, mail)
        (text_id, List.map Domain.Localised.Id.to_int (Domain.Mail.texts body)))
  in
  let* () =
    Table.Mail_event.(
      replace db table (mail_id, mail)
        (event_id, List.map Domain.Event.Id.to_int (Domain.Mail.events body)))
  in
  let* () =
    Table.Mail_form.(
      replace db table (mail_id, mail)
        (form_id, List.map Domain.Form.Id.to_int (Domain.Mail.forms body)))
  in
  let* () =
    Table.Mail_photo.(
      replace db table (mail_id, mail)
        (photo_id, List.map Domain.Photo.Id.to_int (Domain.Mail.photos body)))
  in
  Table.Mail_album.(
    replace db table (mail_id, mail)
      (album_id, List.map Domain.Photo.Album.Id.to_int (Domain.Mail.albums body)))

let insert ~db (m : Domain.Mail.((draft, unit) t)) =
  transaction db (fun () ->
      let* subject = Texts.insert ~db m.subject in
      let* content =
        traverse
          (fun (t : (unit, _) Domain.Localised.text) -> Texts.insert ~db t.text)
          m.content
      in
      let* id = Mail.insert ~db subject content in
      let* () = references ~db id content in
      Lwt_result.return id)

let update ~db (m : Domain.((Mail.id, Localised.id option) Mail.t)) =
  transaction db (fun () ->
      let* _, subject, stored = Mail.get ~db m.id in
      let kept = Domain.Mail.texts stored in
      let* () = Texts.update ~db { id = subject; text = m.subject } in
      let* content =
        traverse
          (fun (t : Domain.Localised.((id option, _) text)) ->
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
