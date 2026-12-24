open Petrol
open Petrol.Sqlite3
open Sql
open Table.Mail_form
module D = Domain

type db = Caqti_lwt.connection

let replace ~db m forms =
  let* () =
    Query.delete ~from:table
    |> Query.where Expr.(mail_id = i (D.Mail.id_to_int m))
    |> exec db
  in
  Port.each
    (fun form ->
      Query.insert ~table
        ~values:
          Expr.
            [
              mail_id := i (D.Mail.id_to_int m);
              form_id := i (D.Form.id_to_int form);
            ]
      |> exec db)
    (List.sort_uniq compare forms)
