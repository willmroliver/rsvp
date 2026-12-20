open Petrol
open Petrol.Sqlite3
open Sql
open Table.Translation
module D = Domain
module Errors = Platform.Encoding.Error

type db = Caqti_lwt.connection

let decode (key, (tag, (written, (outdated, ())))) =
  let open Platform.Encoding.Decode in
  let invalid field r =
    Result.map_error (fun m -> Errors.one field (Invalid m)) r
  in
  let+ language = invalid "language" (Wire.Localised.language.decode tag)
  and+ text = invalid "value" (Wire.Text.codec.decode written) in
  ( D.Localised.Id key,
    (language, ({ text; stale = outdated } : _ D.Localised.translation)) )

let of_texts ~db ids =
  Query.select Expr.[ text_id; language; value; stale ] ~from:table
  |> Query.where (one_of text_id (List.map D.Localised.id_to_int ids))
  |> collect db decode

let rows (localised : D.Text.t D.Localised.t) =
  ( fst localised.source,
    D.Localised.{ text = snd localised.source; stale = false } )
  :: localised.translations

let values t (l, (found : _ D.Localised.translation)) =
  [
    Expr.(text_id := i (D.Localised.id_to_int t));
    Expr.(language := s (Wire.Localised.language.encode l));
    Expr.(value := s (D.Text.to_string found.text));
    Expr.(stale := vl_stat ~ty:Type.bool found.stale);
  ]

let insert ~db t localised =
  each
    (fun row -> Query.insert ~table ~values:(values t row) |> exec db)
    (rows localised)

let update ~db t localised =
  each
    (fun ((l, (found : _ D.Localised.translation)) as row) ->
      let* () =
        Query.update ~table ~set:(values t row)
        |> Query.where
             Expr.(
               text_id = i (D.Localised.id_to_int t)
               && language = s (Wire.Localised.language.encode l)
               && (value <> s (D.Text.to_string found.text)
                  || stale <> vl_stat ~ty:Type.bool found.stale))
        |> exec db
      in
      Query.insert ~table ~values:(values t row)
      |> Query.on_err `IGNORE |> exec db)
    (rows localised)
