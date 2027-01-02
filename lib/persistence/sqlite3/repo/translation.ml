open Petrol
open Petrol.Sqlite3
open Sql
open Table.Translation
module Errors = Encoding.Error

let decode (key, (tag, (written, (outdated, ())))) =
  let open Encoding.Decode in
  let invalid field r =
    Result.map_error (fun m -> Errors.one field (Invalid m)) r
  in
  let+ language = invalid "language" (Wire.Localised.language_codec.decode tag)
  and+ text = invalid "value" (Wire.Text.codec.decode written) in
  ( Domain.Localised.Id.of_int key,
    (language, ({ text; stale = outdated } : _ Domain.Localised.translation)) )

let of_texts ~db ids =
  Query.select Expr.[ text_id; language; value; stale ] ~from:table
  |> Query.where (one_of text_id (List.map Domain.Localised.Id.to_int ids))
  |> collect db decode

let rows (localised : Domain.Text.t Domain.Localised.t) =
  ( fst localised.source,
    Domain.Localised.{ text = snd localised.source; stale = false } )
  :: localised.translations

let values t (l, (found : _ Domain.Localised.translation)) =
  [
    Expr.(text_id := i (Domain.Localised.Id.to_int t));
    Expr.(language := s (Wire.Localised.language_codec.encode l));
    Expr.(value := s (Domain.Text.to_string found.text));
    Expr.(stale := vl_stat ~ty:Type.bool found.stale);
  ]

let insert ~db t localised =
  Port.each
    (fun row -> Query.insert ~table ~values:(values t row) |> exec db)
    (rows localised)

let update ~db t localised =
  Port.each
    (fun ((l, (found : _ Domain.Localised.translation)) as row) ->
      let* () =
        Query.update ~table ~set:(values t row)
        |> Query.where
             Expr.(
               text_id = i (Domain.Localised.Id.to_int t)
               && language = s (Wire.Localised.language_codec.encode l)
               && (value <> s (Domain.Text.to_string found.text)
                  || stale <> vl_stat ~ty:Type.bool found.stale))
        |> exec db
      in
      Query.insert ~table ~values:(values t row)
      |> Query.on_err `IGNORE |> exec db)
    (rows localised)
