open Petrol
open Petrol.Sqlite3
open Sql
open Table.Hook
module D = Domain
module Errors = Platform.Encoding.Error

type db = Caqti_lwt.connection

let codec = Wire.Mail.hook_codec
let by_hook h = Expr.(hook = s (codec.encode h))

let decode (named, (m, ())) =
  Result.map
    (fun h -> (h, D.Mail.Id m))
    (Result.map_error
       (fun e -> Errors.one "hook" (Invalid e))
       (codec.decode named))

let list ~db =
  Query.select Expr.[ hook; mail_id ] ~from:table |> collect db decode

let get ~db h =
  Query.select Expr.[ mail_id ] ~from:table
  |> Query.where (by_hook h)
  |> find db (fun (m, ()) -> Ok (D.Mail.Id m))

let insert ~db h m =
  Query.insert ~table
    ~values:
      Expr.[ hook := s (codec.encode h); mail_id := i (D.Mail.id_to_int m) ]
  |> exec db

let update ~db h m =
  Query.update ~table ~set:Expr.[ mail_id := i (D.Mail.id_to_int m) ]
  |> Query.where (by_hook h)
  |> exec db
