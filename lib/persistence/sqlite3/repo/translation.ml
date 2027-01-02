open Petrol
open Petrol.Sqlite3
open Sql
module T = Table.Translation
module Errors = Encoding.Error

let decode (text_id, (language, (value, (stale, ())))) =
  let open Encoding.Decode in
  let invalid field r =
    Result.map_error (fun m -> Errors.one field (Invalid m)) r
  in
  let+ language =
    invalid "language" (Wire.Localised.language_codec.decode language)
  and+ text = invalid "value" (Wire.Text.codec.decode value) in
  ( Domain.Localised.Id.of_int text_id,
    (language, ({ text; stale } : _ Domain.Localised.translation)) )

let of_texts ~db ids =
  Query.select Expr.[ T.text_id; T.language; T.value; T.stale ] ~from:T.table
  |> Query.where (one_of T.text_id (List.map Domain.Localised.Id.to_int ids))
  |> collect db decode

let rows (localised : Domain.Text.t Domain.Localised.t) =
  ( fst localised.source,
    Domain.Localised.{ text = snd localised.source; stale = false } )
  :: localised.translations

let values t (l, (found : _ Domain.Localised.translation)) =
  [
    Expr.(T.text_id := i (Domain.Localised.Id.to_int t));
    Expr.(T.language := s (Wire.Localised.language_codec.encode l));
    Expr.(T.value := s (Domain.Text.to_string found.text));
    Expr.(T.stale := vl_stat ~ty:Type.bool found.stale);
  ]

let insert ~db t localised =
  Port.each
    (fun row -> Query.insert ~table:T.table ~values:(values t row) |> exec db)
    (rows localised)

let update ~db t localised =
  Port.each
    (fun ((l, (found : _ Domain.Localised.translation)) as row) ->
      let* () =
        Query.update ~table:T.table ~set:(values t row)
        |> Query.where
             Expr.(
               T.text_id = i (Domain.Localised.Id.to_int t)
               && T.language = s (Wire.Localised.language_codec.encode l)
               && (T.value <> s (Domain.Text.to_string found.text)
                  || T.stale <> vl_stat ~ty:Type.bool found.stale))
        |> exec db
      in
      Query.insert ~table:T.table ~values:(values t row)
      |> Query.on_err `IGNORE |> exec db)
    (rows localised)
