open Petrol
open Petrol.Sqlite3
open Sql
open Table.Mail
module Errors = Encoding.Error

let codec = Wire.Mail.expr_codec Wire.Localised.id_codec

let select () =
  Query.select Expr.[ id; subject; content ] ~from:table
  |> Query.order_by_ Expr.[ id ]

let decode (key, (heading, (body, ()))) =
  Result.map
    (fun body ->
      (Domain.Mail.Id.of_int key, Domain.Localised.Id.of_int heading, body))
    (Result.map_error
       (fun e ->
         Errors.one (Wire.Mail.Model.name Domain.Mail.Content) (Invalid e))
       (codec.decode body))

let values heading body =
  [
    Expr.(subject := i (Domain.Localised.Id.to_int heading));
    Expr.(content := s (codec.encode body));
  ]

let by_id m = Expr.(id = i (Domain.Mail.Id.to_int m))
let get ~db m = select () |> Query.where (by_id m) |> find db decode
let list ~db = select () |> collect db decode

let insert ~db heading body =
  Query.insert ~table ~values:(values heading body)
  |> Sql.insert db
  |> Lwt_result.map Domain.Mail.Id.of_int

let update ~db m heading body =
  Query.update ~table ~set:(values heading body)
  |> Query.where (by_id m)
  |> exec db

let delete ~db m = Query.delete ~from:table |> Query.where (by_id m) |> exec db
