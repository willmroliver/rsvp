open Petrol
open Petrol.Sqlite3
open Sql
open Table.Mail_event
module D = Domain

type db = Caqti_lwt.connection

let replace ~db m events =
  let* () =
    Query.delete ~from:table
    |> Query.where Expr.(mail_id = i (D.Mail.id_to_int m))
    |> exec db
  in
  Port.each
    (fun e ->
      Query.insert ~table
        ~values:
          Expr.
            [
              mail_id := i (D.Mail.id_to_int m);
              event_id := i (D.Event.id_to_int e);
            ]
      |> exec db)
    (List.sort_uniq compare events)
