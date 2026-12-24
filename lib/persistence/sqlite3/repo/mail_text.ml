open Petrol
open Petrol.Sqlite3
open Sql
open Table.Mail_text
module D = Domain

type db = Caqti_lwt.connection

let replace ~db m texts =
  let* () =
    Query.delete ~from:table
    |> Query.where Expr.(mail_id = i (D.Mail.id_to_int m))
    |> exec db
  in
  Port.each
    (fun t ->
      Query.insert ~table
        ~values:
          Expr.
            [
              mail_id := i (D.Mail.id_to_int m);
              text_id := i (D.Localised.id_to_int t);
            ]
      |> exec db)
    texts
