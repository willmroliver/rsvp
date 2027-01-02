open Petrol
open Petrol.Sqlite3
open Sql
module T = Table.Album_photo

type db = Caqti_lwt.connection

let ids albums =
  List.map
    (fun (a : _ Domain.Photo.Album.t) -> Domain.Photo.Album.Id.to_int a.id)
    albums

let filed ~db albums shown =
  let album, key = Expr.as_ Table.Album.id ~name:"album_pk" in
  Query.select Expr.(key :: Photo.columns) ~from:Table.Photo.table
  |> Query.join
       (Query.select Expr.[ album ] ~from:Table.Album.table
       |> Query.where (one_of Table.Album.id (ids albums)))
       ~on:(shown key)
  |> Query.order_by_ Photo.taken_order
  |> collect db (fun (a, row) ->
      Result.map
        (fun p -> (Domain.Photo.Album.Id.of_int a, p))
        (Photo.decode row))

let of_albums ~db albums =
  let+ rows = filed ~db albums Photo.in_album in
  List.map (fun (a : _ Domain.Photo.Album.t) -> (a, under a.id rows)) albums

let list ~db albums (args : Encoding.Listing.args) =
  let* counts =
    Query.select Expr.[ T.album_id; count_star ] ~from:T.table
    |> Query.where (one_of T.album_id (ids albums))
    |> Query.group_by Expr.[ T.album_id ]
    |> collect db (fun (a, (n, ())) -> Ok (Domain.Photo.Album.Id.of_int a, n))
  in
  let+ rows =
    filed ~db albums (fun album ->
        Expr.in_ Table.Photo.id
          (Query.select Expr.[ Table.Photo.id ] ~from:Table.Photo.table
          |> Query.where (Photo.in_album album)
          |> Query.order_by_ Photo.taken_order
          |> Query.offset (Expr.i (Encoding.Listing.Offset.to_int args.off))
          |> Query.limit (Expr.i (Encoding.Listing.Limit.to_int args.lim))))
  in
  List.map
    (fun (a : _ Domain.Photo.Album.t) ->
      ( a,
        ({
           args;
           total = Option.value ~default:0 (List.assoc_opt a.id counts);
           items = under a.id rows;
         }
          : _ Encoding.Listing.page) ))
    albums

let of_photo ~db p =
  Query.select Expr.[ T.album_id ] ~from:T.table
  |> Query.where Expr.(T.photo_id = i (Domain.Photo.Id.to_int p))
  |> collect db (fun (a, ()) -> Ok (Domain.Photo.Album.Id.of_int a))

let insert ~db a photos =
  Port.each
    (fun p ->
      Query.insert ~table:T.table
        ~values:
          Expr.
            [
              T.album_id := i (Domain.Photo.Album.Id.to_int a);
              T.photo_id := i (Domain.Photo.Id.to_int p);
            ]
      |> exec db)
    photos

let insert_matching ~db a filter =
  let* photos =
    Query.select Expr.[ Table.Photo.id ] ~from:Table.Photo.table
    |> Query.where (Photo.shown filter)
    |> collect db (fun (p, ()) -> Ok (Domain.Photo.Id.of_int p))
  in
  insert ~db a photos

let replace ~db p albums =
  Sql.replace db T.table
    (T.photo_id, Domain.Photo.Id.to_int p)
    (T.album_id, List.map Domain.Photo.Album.Id.to_int albums)
