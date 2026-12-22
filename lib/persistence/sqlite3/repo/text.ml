open Petrol
open Petrol.Sqlite3
open Sql
open Table.Text
module D = Domain
module Errors = Encoding.Error

type db = Caqti_lwt.connection

let select () = Query.select Expr.[ id; source ] ~from:table

let decode (key, (tag, ())) =
  Wire.Localised.language.decode tag
  |> Result.map (fun language -> (D.Localised.Id key, language))
  |> Result.map_error (fun m -> Errors.one "source" (Invalid m))

let by_id t = Expr.(id = i (D.Localised.id_to_int t))
let list ~db = select () |> collect db decode

let of_ids ~db ids =
  select ()
  |> Query.where (one_of id (List.map D.Localised.id_to_int ids))
  |> collect db decode

let insert ~db language =
  Query.insert ~table
    ~values:Expr.[ source := s (Wire.Localised.language.encode language) ]
  |> Sql.insert db
  |> Lwt_result.map (fun i -> D.Localised.Id i)

let update ~db t language =
  let tag = Wire.Localised.language.encode language in
  Query.update ~table ~set:Expr.[ source := s tag ]
  |> Query.where Expr.(by_id t && source <> s tag)
  |> exec db

let delete_unused ~db =
  let unused column table =
    Expr.(not (in_ id (Query.select [ column ] ~from:table)))
  in
  Query.delete ~from:table
  |> Query.where
       Expr.(
         unused Table.Event.title Table.Event.table
         && (not
               (in_ id
                  (Query.select
                     [ Table.Event.description ]
                     ~from:Table.Event.table
                  |> Query.where (is_not_null Table.Event.description))))
         && unused Table.Form.title Table.Form.table
         && unused Table.Question.prompt Table.Question.table
         && unused Table.Choice.label Table.Choice.table
         && unused Table.Mail.subject Table.Mail.table
         && unused Table.Mail_text.text_id Table.Mail_text.table
         && unused Table.Album.title Table.Album.table
         && not
              (in_ id
                 (Query.select
                    [ Table.Album.description ]
                    ~from:Table.Album.table
                 |> Query.where (is_not_null Table.Album.description))))
  |> exec db
