open Petrol
open Petrol.Sqlite3
open Sql
open Table.Mail_photo
module D = Domain

type db = Caqti_lwt.connection

let replace ~db m photos =
  let* () =
    Query.delete ~from:table
    |> Query.where Expr.(mail_id = i (D.Mail.id_to_int m))
    |> exec db
  in
  Port.each
    (fun photo ->
      Query.insert ~table
        ~values:
          Expr.
            [
              mail_id := i (D.Mail.id_to_int m);
              photo_id := i (D.Photo.id_to_int photo);
            ]
      |> exec db)
    (List.sort_uniq compare photos)
