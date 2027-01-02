open Petrol
open Petrol.Sqlite3
open Sql
module T = Table.Question
module Errors = Encoding.Error

let select () =
  Query.order_by_ Expr.[ T.position; T.id ]
  @@ Query.select
       Expr.[ T.form_id; T.prompt; T.id; nullable T.named; T.kind ]
       ~from:T.table

let decode texts choices (form_id, (prompt, (id, (named, (kind, ()))))) =
  let open Encoding.Decode in
  Result.join
    (let+ prompt = Texts.decode texts prompt
     and+ kind =
       Wire.Form.Question.Kind.codec.decode kind
       |> Result.map_error (fun m -> Errors.one "kind" (Invalid m))
     and+ choices = all (List.map (Choice.decode texts) (under id choices)) in
     Wire.Form.Question.make ?builtin:named prompt kind choices
     |> Result.map (fun q ->
         ( Domain.Form.Id.of_int form_id,
           Domain.Form.Question.with_id (Domain.Form.Question.Id.of_int id) q )))

let by_id q = Expr.(T.id = i (Domain.Form.Question.Id.to_int q))
let get ~db q = select () |> Query.where (by_id q) |> find db Result.ok
let list ~db = select () |> collect db Result.ok

let of_forms ~db forms =
  select ()
  |> Query.where (one_of T.form_id (List.map Domain.Form.Id.to_int forms))
  |> collect db Result.ok

let ids_of_forms forms =
  Query.select Expr.[ T.id ] ~from:T.table
  |> Query.where Expr.(in_ T.form_id forms)

let ids_of_form form =
  Query.select Expr.[ T.id ] ~from:T.table
  |> Query.where Expr.(T.form_id = i (Domain.Form.Id.to_int form))

let form ~db q =
  Query.select Expr.[ T.form_id ] ~from:T.table
  |> Query.where (by_id q)
  |> find db (fun (f, ()) -> Ok (Domain.Form.Id.of_int f))

let builtin ~db form name =
  select ()
  |> Query.where
       Expr.(T.form_id = i (Domain.Form.Id.to_int form) && T.named = s name)
  |> collect db Result.ok

let values (Domain.Form.Question.Question q) asked =
  [
    Expr.(T.prompt := i (Domain.Localised.Id.to_int asked));
    Expr.(T.kind := s Wire.Form.Question.Kind.(codec.encode (tag q.kind)));
  ]

let insert ~db form q asked position_ =
  Query.insert ~table:T.table
    ~values:
      (Expr.(T.form_id := i (Domain.Form.Id.to_int form))
      :: Expr.(T.position := i position_)
      :: maybe T.named (Domain.Form.Question.builtin q)
      :: values q asked)
  |> Sql.insert db
  |> Lwt_result.map Domain.Form.Question.Id.of_int

let update ~db q asked =
  Query.update ~table:T.table ~set:(values q asked)
  |> Query.where (by_id (Domain.Form.Question.id q))
  |> exec db

let reorder ~db questions =
  transaction db (fun () ->
      Port.each
        (fun (n, q) ->
          Query.update ~table:T.table ~set:Expr.[ T.position := i n ]
          |> Query.where (by_id (Domain.Form.Question.id q))
          |> exec db)
        (List.mapi (fun n q -> (n, q)) questions))

let delete ~db q =
  Query.delete ~from:T.table |> Query.where (by_id q) |> exec db
