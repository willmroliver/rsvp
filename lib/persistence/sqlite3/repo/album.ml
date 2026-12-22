open Petrol
open Petrol.Sqlite3
open Sql
open Table.Album
module D = Domain
module W = Wire.Photo.Album.Model
module Errors = Encoding.Error

type db = Caqti_lwt.connection

let select () =
  Query.select Expr.[ title; nullable description; id; access ] ~from:table

let texts (heading, (details, _)) =
  List.map (fun t -> D.Localised.Id t) (heading :: Option.to_list details)

let key (_, (_, (k, _))) = D.Photo.Album.Id k

let decode texts groups (heading, (details, (k, (way, ())))) =
  let open Encoding.Decode in
  let+ title = Texts.find texts heading
  and+ description =
    Option.fold ~none:(Ok None)
      ~some:(fun d -> Result.map Option.some (Texts.find texts d))
      details
  and+ access = W.field [ (W.name Access, way) ] Access in
  ({
     id = D.Photo.Album.Id k;
     title;
     description;
     audience = D.Photo.Album.audience (under (D.Photo.Album.Id k) groups);
     access;
   }
    : _ D.Photo.Album.t)

let values (a : _ D.Photo.Album.t) (heading, details) =
  [
    Expr.(title := i (D.Localised.id_to_int heading));
    Option.fold ~none:(Expr.unset description)
      ~some:(fun d -> Expr.(description := i (D.Localised.id_to_int d)))
      details;
    Expr.(access := s (Wire.Photo.Album.access_codec.encode a.access));
  ]

let by_id a = Expr.(id = i (D.Photo.Album.id_to_int a))
let get ~db a = select () |> Query.where (by_id a) |> find db Result.ok

let list ~db =
  select () |> Query.order_by id ~direction:`ASC |> collect db Result.ok

let insert ~db a texts =
  Query.insert ~table ~values:(values a texts)
  |> Sql.insert db
  |> Lwt_result.map (fun i -> D.Photo.Album.Id i)

let update ~db (a : D.Photo.Album.id D.Photo.Album.t) texts =
  Query.update ~table ~set:(values a texts)
  |> Query.where (by_id a.id)
  |> exec db

let delete ~db a = Query.delete ~from:table |> Query.where (by_id a) |> exec db
