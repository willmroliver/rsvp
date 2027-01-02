open Petrol
open Petrol.Sqlite3
open Sql
module T = Table.Hook
module Errors = Encoding.Error

type db = Caqti_lwt.connection

let codec = Wire.Mail.hook_codec
let by_hook h = Expr.(T.hook = s (codec.encode h))

let decode (hook, (mail_id, ())) =
  Result.map
    (fun h -> (h, Domain.Mail.Id.of_int mail_id))
    (Result.map_error
       (fun e -> Errors.one "hook" (Invalid e))
       (codec.decode hook))

let list ~db =
  Query.select Expr.[ T.hook; T.mail_id ] ~from:T.table |> collect db decode

let get ~db h =
  Query.select Expr.[ T.mail_id ] ~from:T.table
  |> Query.where (by_hook h)
  |> find db (fun (m, ()) -> Ok (Domain.Mail.Id.of_int m))

let insert ~db h m =
  Query.insert ~table:T.table
    ~values:
      Expr.
        [
          T.hook := s (codec.encode h); T.mail_id := i (Domain.Mail.Id.to_int m);
        ]
  |> exec db

let update ~db h m =
  Query.update ~table:T.table
    ~set:Expr.[ T.mail_id := i (Domain.Mail.Id.to_int m) ]
  |> Query.where (by_hook h)
  |> exec db
