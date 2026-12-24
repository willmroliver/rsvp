open Petrol
open Petrol.Sqlite3
open Sql
open Table.Mail_album
module D = Domain

type db = Caqti_lwt.connection

let replace ~db m albums =
  let* () =
    Query.delete ~from:table
    |> Query.where Expr.(mail_id = i (D.Mail.id_to_int m))
    |> exec db
  in
  Port.each
    (fun album ->
      Query.insert ~table
        ~values:
          Expr.
            [
              mail_id := i (D.Mail.id_to_int m);
              album_id := i (D.Photo.Album.id_to_int album);
            ]
      |> exec db)
    (List.sort_uniq compare albums)
