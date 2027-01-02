open Petrol
open Petrol.Sqlite3
open Sql
open Table.Tag

type db = Caqti_lwt.connection

let select () =
  Query.select Expr.[ id; name ] ~from:table
  |> Query.order_by name ~direction:`ASC

let decode (key, (text, ())) =
  Result.map
    (fun (t : Domain.Tag.(draft t)) : _ Domain.Tag.t ->
      { t with id = Domain.Tag.Id.of_int key })
    (Wire.Tag.decode [ (Wire.Tag.Model.name Name, text) ])

let joined () =
  let key, key_ref = Expr.as_ id ~name:"tag_pk" in
  let label, label_ref = Expr.as_ name ~name:"tag_name" in
  ( Query.select Expr.[ key; label ] ~from:table,
    key_ref,
    label_ref,
    Expr.[ key_ref; label_ref ] )

let by_id t = Expr.(id = i (Domain.Tag.Id.to_int t))
let list ~db = select () |> collect db decode

let insert ~db (t : Domain.Tag.(draft t)) =
  Query.insert ~table ~values:Expr.[ name := s (Domain.Text.to_string t.name) ]
  |> Sql.insert db
  |> Lwt_result.map Domain.Tag.Id.of_int

let update ~db (t : Domain.Tag.(id t)) =
  Query.update ~table ~set:Expr.[ name := s (Domain.Text.to_string t.name) ]
  |> Query.where (by_id t.id)
  |> exec db

let delete ~db t = Query.delete ~from:table |> Query.where (by_id t) |> exec db
