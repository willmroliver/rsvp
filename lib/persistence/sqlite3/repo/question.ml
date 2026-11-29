open Petrol
open Petrol.Sqlite3
open Sql
open Table.Question
module D = Domain
module N = Wire.Form.Question.Name

type db = Caqti_lwt.connection

let select () =
  Query.order_by_ Expr.[ position; id ]
  @@ Query.select
       Expr.[ id; nullable named; prompt; kind; nullable options ]
       ~from:table

let decode (key, (builtin, (asked, (shape, (choices, ()))))) =
  Wire.Form.Question.decode ?builtin
    [ (N.prompt, asked); (N.kind, shape); (N.options, opt choices) ]
  |> Result.map (D.Form.Question.with_id (D.Form.Question.Id key))

let values q =
  let draft = Wire.Form.Question.draft q in
  [
    Expr.(prompt := s (D.Text.to_string draft.prompt));
    Expr.(kind := s (Wire.Form.Question.Kind.codec.encode draft.kind));
    Expr.(options := s draft.options);
  ]

let by_id q = Expr.(id = i (D.Form.Question.id_to_int q))
let get ~db q = select () |> Query.where (by_id q) |> find db decode
let list ~db = select () |> collect db decode

let of_forms ~db forms =
  Query.order_by_ Expr.[ position; id ]
  @@ Query.select
       Expr.[ form_id; id; nullable named; prompt; kind; nullable options ]
       ~from:table
  |> Query.where (one_of form_id (List.map D.Form.id_to_int forms))
  |> collect db (fun (f, row) ->
      Result.map (fun q -> (D.Form.Id f, q)) (decode row))

let ids_of_forms forms =
  Query.select Expr.[ id ] ~from:table |> Query.where Expr.(in_ form_id forms)

let form ~db q =
  Query.select Expr.[ form_id ] ~from:table
  |> Query.where (by_id q)
  |> find db (fun (f, ()) -> Ok (D.Form.Id f))

let builtin ~db form name =
  select ()
  |> Query.where Expr.(form_id = i (D.Form.id_to_int form) && named = s name)
  |> collect db decode
  |> Lwt_result.map (fun questions -> List.nth_opt questions 0)

let insert ~db form q =
  transaction db (fun () ->
      let* siblings = of_forms ~db [ form ] in
      Query.insert ~table
        ~values:
          (Expr.(form_id := i (D.Form.id_to_int form))
          :: Expr.(position := i (List.length siblings))
          :: maybe named (D.Form.Question.builtin q)
          :: values q)
      |> Sql.insert db
      |> Lwt_result.map (fun i -> D.Form.Question.Id i))

let update ~db q =
  Query.update ~table ~set:(values q)
  |> Query.where (by_id (D.Form.Question.id q))
  |> exec db

let reorder ~db questions =
  transaction db (fun () ->
      each
        (fun (n, q) ->
          Query.update ~table ~set:Expr.[ position := i n ]
          |> Query.where (by_id (D.Form.Question.id q))
          |> exec db)
        (List.mapi (fun n q -> (n, q)) questions))

let delete ~db q = Query.delete ~from:table |> Query.where (by_id q) |> exec db
