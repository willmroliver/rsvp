open Petrol
open Petrol.Sqlite3
open Sql
module T = Table.Text
module Errors = Encoding.Error

let select () = Query.select Expr.[ T.id; T.source ] ~from:T.table

let decode (id, (source, ())) =
  Wire.Localised.language_codec.decode source
  |> Result.map (fun language -> (Domain.Localised.Id.of_int id, language))
  |> Result.map_error (fun m -> Errors.one "source" (Invalid m))

let by_id t = Expr.(T.id = i (Domain.Localised.Id.to_int t))
let list ~db = select () |> collect db decode

let of_ids ~db ids =
  select ()
  |> Query.where (one_of T.id (List.map Domain.Localised.Id.to_int ids))
  |> collect db decode

let insert ~db language =
  Query.insert ~table:T.table
    ~values:
      Expr.[ T.source := s (Wire.Localised.language_codec.encode language) ]
  |> Sql.insert db
  |> Lwt_result.map Domain.Localised.Id.of_int

let update ~db t language =
  let tag = Wire.Localised.language_codec.encode language in
  Query.update ~table:T.table ~set:Expr.[ T.source := s tag ]
  |> Query.where Expr.(by_id t && T.source <> s tag)
  |> exec db

let references =
  Domain.Localised.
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

let delete_unused ~db =
  Query.delete ~from:T.table
  |> Query.where
       (List.fold_left
          (fun unused (_, column, owner) ->
            Expr.(
              unused
              && not
                   (in_ T.id
                      (Query.select [ column ] ~from:owner
                      |> Query.where (is_not_null column)))))
          Expr.true_ references)
  |> exec db
