open Petrol
open Petrol.Sqlite3
open Sql
open Table.Album_photo

type db = Caqti_lwt.connection

let of_albums ~db albums =
  let photos, key, photo = Photo.joined () in
  let+ rows =
    Query.select Expr.(album_id :: photo) ~from:table
    |> Query.join photos ~on:Expr.(photo_id = key)
    |> Query.where
         (one_of album_id
            (List.map
               (fun (a : _ Domain.Photo.Album.t) ->
                 Domain.Photo.Album.Id.to_int a.id)
               albums))
    |> collect db (fun (a, row) ->
        Result.map
          (fun p -> (Domain.Photo.Album.Id.of_int a, p))
          (Photo.decode row))
  in
  List.map
    (fun (a : _ Domain.Photo.Album.t) ->
      (a, Domain.Photo.chronological (under a.id rows)))
    albums

let of_photo ~db p =
  Query.select Expr.[ album_id ] ~from:table
  |> Query.where Expr.(photo_id = i (Domain.Photo.Id.to_int p))
  |> collect db (fun (a, ()) -> Ok (Domain.Photo.Album.Id.of_int a))

let insert ~db a photos =
  Port.each
    (fun p ->
      Query.insert ~table
        ~values:
          Expr.
            [
              album_id := i (Domain.Photo.Album.Id.to_int a);
              photo_id := i (Domain.Photo.Id.to_int p);
            ]
      |> exec db)
    photos

let replace ~db p albums =
  Sql.replace db table
    (photo_id, Domain.Photo.Id.to_int p)
    (album_id, List.map Domain.Photo.Album.Id.to_int albums)
