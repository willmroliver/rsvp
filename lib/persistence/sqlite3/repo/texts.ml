open Sql
module D = Domain
module Errors = Encoding.Error

type db = Caqti_lwt.connection

let assemble ~db rows =
  let* translations = Translation.of_texts ~db (List.map fst rows) in
  Port.all
    (fun (id, source) ->
      Lwt.return
        (Option.to_result ~none:(Error.Backend "text without its source")
           (Option.map
              (fun text -> ({ id; text } : (_, _) D.Localised.text))
              (D.Localised.stored source (under id translations)))))
    rows

let of_ids ~db ids = Lwt_result.bind (Text.of_ids ~db ids) (assemble ~db)
let list ~db = Lwt_result.bind (Text.list ~db) (assemble ~db)

let get ~db t =
  let* texts = of_ids ~db [ t ] in
  Lwt.return (Option.to_result ~none:Error.Not_found (List.nth_opt texts 0))

let use ~db t =
  let open Petrol in
  let open Petrol.Sqlite3 in
  let* found =
    Port.all
      (fun (use, column, table) ->
        Query.select Expr.[ column ] ~from:table
        |> Query.where Expr.(column = i (D.Localised.id_to_int t))
        |> collect db (fun _ -> Ok use))
      D.Localised.
        [
          (Event_title, Table.Event.title, Table.Event.table);
          (Event_description, Table.Event.description, Table.Event.table);
          (Form_title, Table.Form.title, Table.Form.table);
          (Question_prompt, Table.Question.prompt, Table.Question.table);
          (Choice_label, Table.Choice.label, Table.Choice.table);
          (Mail_subject, Table.Mail.subject, Table.Mail.table);
          (Mail_text, Table.Mail_text.text_id, Table.Mail_text.table);
          (Album_title, Table.Album.title, Table.Album.table);
          (Album_description, Table.Album.description, Table.Album.table);
        ]
  in
  Lwt.return
    (match List.concat found with
    | use :: _ -> Ok use
    | [] -> Error Error.Not_found)

let find texts key =
  Option.to_result
    ~none:(Errors.one "text" Missing)
    (Option.map
       (fun (t : (_, _) D.Localised.text) -> t.text)
       (List.find_opt
          (fun (t : (_, _) D.Localised.text) -> t.id = D.Localised.Id key)
          texts))

let insert ~db (localised : D.Text.t D.Localised.t) =
  let* t = Text.insert ~db (fst localised.source) in
  let* () = Translation.insert ~db t localised in
  Lwt_result.return t

let update ~db ({ id; text } : (D.Localised.id, D.Text.t) D.Localised.text) =
  let* () = Text.update ~db id (fst text.source) in
  Translation.update ~db id text

let delete_unused = Text.delete_unused
