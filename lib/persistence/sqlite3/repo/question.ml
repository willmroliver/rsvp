open Petrol
open Petrol.Sqlite3
open Sql
open Table.Question
module Errors = Encoding.Error

let select () =
  Query.order_by_ Expr.[ position; id ]
  @@ Query.select Expr.[ form_id; prompt; id; nullable named; kind ] ~from:table

let decode texts choices (f, (asked, (key, (builtin, (shape, ()))))) =
  let open Encoding.Decode in
  Result.join
    (let+ prompt = Texts.decode texts asked
     and+ kind =
       Wire.Form.Question.Kind.codec.decode shape
       |> Result.map_error (fun m -> Errors.one "kind" (Invalid m))
     and+ choices = all (List.map (Choice.decode texts) (under key choices)) in
     Wire.Form.Question.make ?builtin prompt kind choices
     |> Result.map (fun q ->
         ( Domain.Form.Id.of_int f,
           Domain.Form.Question.with_id (Domain.Form.Question.Id.of_int key) q
         )))

let by_id q = Expr.(id = i (Domain.Form.Question.Id.to_int q))
let get ~db q = select () |> Query.where (by_id q) |> find db Result.ok
let list ~db = select () |> collect db Result.ok

let of_forms ~db forms =
  select ()
  |> Query.where (one_of form_id (List.map Domain.Form.Id.to_int forms))
  |> collect db Result.ok

let ids_of_forms forms =
  Query.select Expr.[ id ] ~from:table |> Query.where Expr.(in_ form_id forms)

let ids_of_form form =
  Query.select Expr.[ id ] ~from:table
  |> Query.where Expr.(form_id = i (Domain.Form.Id.to_int form))

let form ~db q =
  Query.select Expr.[ form_id ] ~from:table
  |> Query.where (by_id q)
  |> find db (fun (f, ()) -> Ok (Domain.Form.Id.of_int f))

let builtin ~db form name =
  select ()
  |> Query.where
       Expr.(form_id = i (Domain.Form.Id.to_int form) && named = s name)
  |> collect db Result.ok

let values (Domain.Form.Question.Question q) asked =
  [
    Expr.(prompt := i (Domain.Localised.Id.to_int asked));
    Expr.(kind := s Wire.Form.Question.Kind.(codec.encode (tag q.kind)));
  ]

let insert ~db form q asked position_ =
  Query.insert ~table
    ~values:
      (Expr.(form_id := i (Domain.Form.Id.to_int form))
      :: Expr.(position := i position_)
      :: maybe named (Domain.Form.Question.builtin q)
      :: values q asked)
  |> Sql.insert db
  |> Lwt_result.map Domain.Form.Question.Id.of_int

let update ~db q asked =
  Query.update ~table ~set:(values q asked)
  |> Query.where (by_id (Domain.Form.Question.id q))
  |> exec db

let reorder ~db questions =
  transaction db (fun () ->
      Port.each
        (fun (n, q) ->
          Query.update ~table ~set:Expr.[ position := i n ]
          |> Query.where (by_id (Domain.Form.Question.id q))
          |> exec db)
        (List.mapi (fun n q -> (n, q)) questions))

let delete ~db q = Query.delete ~from:table |> Query.where (by_id q) |> exec db
