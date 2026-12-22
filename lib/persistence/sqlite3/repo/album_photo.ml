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
  let* rows =
    pairs ~db (one_of album_id (List.map D.Photo.Album.id_to_int albums))
  in
  let* photos = Photo.of_ids ~db (List.sort_uniq compare (List.map snd rows)) in
  Lwt_result.return
    (List.concat_map
       (fun a ->
         List.map
           (fun p -> (a, p))
           (D.Photo.chronological
              (List.filter
                 (fun (p : _ D.Photo.t) -> List.mem (a, p.id) rows)
                 photos)))
       albums)

let of_photo ~db p =
  Lwt_result.map (List.map fst)
    (pairs ~db Expr.(photo_id = i (D.Photo.id_to_int p)))

let insert ~db a photos =
  each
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
  each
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
