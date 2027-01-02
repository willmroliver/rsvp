open Petrol
open Petrol.Sqlite3
open Sql
module T = Table.Album
module Errors = Encoding.Error

let select () =
  Query.select
    Expr.[ T.title; nullable T.description; T.id; T.access ]
    ~from:T.table

let texts (title, (description, _)) =
  List.map Domain.Localised.Id.of_int (title :: Option.to_list description)

let key (_, (_, (id, _))) = Domain.Photo.Album.Id.of_int id

let decode texts keys (title, (description, (id, (access, ())))) =
  let open Encoding.Decode in
  let+ title = Texts.decode texts title
  and+ description =
    Option.fold ~none:(Ok None)
      ~some:(fun d -> Result.map Option.some (Texts.decode texts d))
      description
  and+ access =
    Wire.Photo.Album.Model.field
      [ (Wire.Photo.Album.Model.name Access, access) ]
      Access
  and+ audience =
    (Wire.User.group_codec Encoding.Codec.identity).decode
      (under (Domain.Photo.Album.Id.of_int id) keys)
  in
  ({
     id = Domain.Photo.Album.Id.of_int id;
     title;
     description;
     audience;
     access;
   }
    : _ Domain.Photo.Album.t)

let values (a : _ Domain.Photo.Album.t) (heading, details) =
  [
    Expr.(T.title := i (Domain.Localised.Id.to_int heading));
    Option.fold ~none:(Expr.unset T.description)
      ~some:(fun d -> Expr.(T.description := i (Domain.Localised.Id.to_int d)))
      details;
    Expr.(T.access := s (Wire.Photo.Album.access_codec.encode a.access));
  ]

let by_id a = Expr.(T.id = i (Domain.Photo.Album.Id.to_int a))
let get ~db a = select () |> Query.where (by_id a) |> find db Result.ok

let list ~db =
  select () |> Query.order_by T.id ~direction:`ASC |> collect db Result.ok

let of_ids ~db ids =
  select ()
  |> Query.where (one_of T.id (List.map Domain.Photo.Album.Id.to_int ids))
  |> collect db Result.ok

let holding p =
  Expr.(
    in_ T.id
      (Query.select [ Table.Album_photo.album_id ] ~from:Table.Album_photo.table
      |> Query.where (Table.Album_photo.photo_id = i (Domain.Photo.Id.to_int p))
      ))

let reaching ~db reaches =
  select () |> Query.where reaches
  |> Query.order_by T.id ~direction:`ASC
  |> collect db Result.ok

let insert ~db a texts =
  Query.insert ~table:T.table ~values:(values a texts)
  |> Sql.insert db
  |> Lwt_result.map Domain.Photo.Album.Id.of_int

let update ~db (a : Domain.Photo.Album.(id t)) texts =
  Query.update ~table:T.table ~set:(values a texts)
  |> Query.where (by_id a.id)
  |> exec db

let delete ~db a =
  Query.delete ~from:T.table |> Query.where (by_id a) |> exec db
