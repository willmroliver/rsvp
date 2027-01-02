open Petrol
open Petrol.Sqlite3
open Sql
open Table.Album
module Errors = Encoding.Error

let select () =
  Query.select Expr.[ title; nullable description; id; access ] ~from:table

let texts (heading, (details, _)) =
  List.map Domain.Localised.Id.of_int (heading :: Option.to_list details)

let key (_, (_, (k, _))) = Domain.Photo.Album.Id.of_int k

let decode texts keys (heading, (details, (k, (way, ())))) =
  let open Encoding.Decode in
  let+ title = Texts.decode texts heading
  and+ description =
    Option.fold ~none:(Ok None)
      ~some:(fun d -> Result.map Option.some (Texts.decode texts d))
      details
  and+ access =
    Wire.Photo.Album.Model.field
      [ (Wire.Photo.Album.Model.name Access, way) ]
      Access
  and+ audience =
    (Wire.User.group_codec Encoding.Codec.identity).decode
      (under (Domain.Photo.Album.Id.of_int k) keys)
  in
  ({ id = Domain.Photo.Album.Id.of_int k; title; description; audience; access }
    : _ Domain.Photo.Album.t)

let values (a : _ Domain.Photo.Album.t) (heading, details) =
  [
    Expr.(title := i (Domain.Localised.Id.to_int heading));
    Option.fold ~none:(Expr.unset description)
      ~some:(fun d -> Expr.(description := i (Domain.Localised.Id.to_int d)))
      details;
    Expr.(access := s (Wire.Photo.Album.access_codec.encode a.access));
  ]

let by_id a = Expr.(id = i (Domain.Photo.Album.Id.to_int a))
let get ~db a = select () |> Query.where (by_id a) |> find db Result.ok

let list ~db =
  select () |> Query.order_by id ~direction:`ASC |> collect db Result.ok

let of_ids ~db ids =
  select ()
  |> Query.where (one_of id (List.map Domain.Photo.Album.Id.to_int ids))
  |> collect db Result.ok

let holding p =
  Expr.(
    in_ id
      (Query.select [ Table.Album_photo.album_id ] ~from:Table.Album_photo.table
      |> Query.where (Table.Album_photo.photo_id = i (Domain.Photo.Id.to_int p))
      ))

let reaching ~db reaches =
  select () |> Query.where reaches
  |> Query.order_by id ~direction:`ASC
  |> collect db Result.ok

let insert ~db a texts =
  Query.insert ~table ~values:(values a texts)
  |> Sql.insert db
  |> Lwt_result.map Domain.Photo.Album.Id.of_int

let update ~db (a : Domain.Photo.Album.(id t)) texts =
  Query.update ~table ~set:(values a texts)
  |> Query.where (by_id a.id)
  |> exec db

let delete ~db a = Query.delete ~from:table |> Query.where (by_id a) |> exec db
