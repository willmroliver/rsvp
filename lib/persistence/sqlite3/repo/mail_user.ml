open Petrol
open Petrol.Sqlite3
open Sql
module T = Table.Mail_user

type db = Caqti_lwt.connection

let now () =
  let t = Unix.gmtime (Unix.gettimeofday ()) in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02dZ" (t.tm_year + 1900)
    (t.tm_mon + 1) t.tm_mday t.tm_hour t.tm_min t.tm_sec

let insert ~db m u =
  Query.insert ~table:T.table
    ~values:
      Expr.
        [
          T.mail_id := i (Domain.Mail.Id.to_int m);
          T.user_id := i (Domain.User.Id.to_int u);
          T.sent := s (now ());
        ]
  |> exec db

let received m =
  Query.select Expr.[ T.user_id ] ~from:T.table
  |> Query.where Expr.(T.mail_id = i (Domain.Mail.Id.to_int m))

let of_mail ~db m =
  received m
  |> collect db (fun (u, ()) -> Ok (Domain.User.Id.of_int u))
  |> Lwt_result.map (List.sort_uniq compare)
