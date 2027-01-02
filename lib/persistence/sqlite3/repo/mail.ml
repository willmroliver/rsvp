open Petrol
open Petrol.Sqlite3
open Sql
module T = Table.Mail
module Errors = Encoding.Error

let codec = Wire.Mail.expr_codec Wire.Localised.id_codec

let select () =
  Query.select Expr.[ T.id; T.subject; T.content ] ~from:T.table
  |> Query.order_by_ Expr.[ T.id ]

let decode (id, (subject, (content, ()))) =
  Result.map
    (fun content ->
      (Domain.Mail.Id.of_int id, Domain.Localised.Id.of_int subject, content))
    (Result.map_error
       (fun e ->
         Errors.one (Wire.Mail.Model.name Domain.Mail.Content) (Invalid e))
       (codec.decode content))

let values heading body =
  [
    Expr.(T.subject := i (Domain.Localised.Id.to_int heading));
    Expr.(T.content := s (codec.encode body));
  ]

let by_id m = Expr.(T.id = i (Domain.Mail.Id.to_int m))
let get ~db m = select () |> Query.where (by_id m) |> find db decode
let list ~db = select () |> collect db decode

let insert ~db heading body =
  Query.insert ~table:T.table ~values:(values heading body)
  |> Sql.insert db
  |> Lwt_result.map Domain.Mail.Id.of_int

let update ~db m heading body =
  Query.update ~table:T.table ~set:(values heading body)
  |> Query.where (by_id m)
  |> exec db

let delete ~db m =
  Query.delete ~from:T.table |> Query.where (by_id m) |> exec db
