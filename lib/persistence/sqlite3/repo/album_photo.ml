open Petrol
open Petrol.Sqlite3
open Sql
open Table.Album_photo
module D = Domain

type db = Caqti_lwt.connection

let pairs ~db where =
  Query.select Expr.[ album_id; photo_id ] ~from:table
  |> Query.where where
  |> collect db (fun (a, (p, ())) -> Ok (D.Photo.Album.Id a, D.Photo.Id p))

let of_albums ~db albums =
  let photos, key, photo = Photo.joined () in
  let+ rows =
    Query.select Expr.(album_id :: photo) ~from:table
    |> Query.join photos ~on:Expr.(photo_id = key)
    |> Query.where (one_of album_id (List.map D.Photo.Album.id_to_int albums))
    |> collect db (fun (a, row) ->
        Result.map (fun p -> (D.Photo.Album.Id a, p)) (Photo.decode row))
  in
  List.concat_map
    (fun a ->
      List.map
        (fun p -> (a, p))
        (D.Photo.chronological
           (List.filter_map (fun (k, p) -> if k = a then Some p else None) rows)))
    albums

let of_photo ~db p =
  Lwt_result.map (List.map fst)
    (pairs ~db Expr.(photo_id = i (D.Photo.id_to_int p)))

let insert ~db a photos =
  Port.each
    (fun p ->
      Query.insert ~table
        ~values:
          Expr.
            [
              album_id := i (D.Photo.Album.id_to_int a);
              photo_id := i (D.Photo.id_to_int p);
            ]
      |> exec db)
    photos

let replace ~db p albums =
  let* () =
    Query.delete ~from:table
    |> Query.where Expr.(photo_id = i (D.Photo.id_to_int p))
    |> exec db
  in
  Port.each
    (fun a ->
      Query.insert ~table
        ~values:
          Expr.
            [
              album_id := i (D.Photo.Album.id_to_int a);
              photo_id := i (D.Photo.id_to_int p);
            ]
      |> exec db)
    (List.sort_uniq compare albums)
