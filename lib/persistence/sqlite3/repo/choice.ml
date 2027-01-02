open Petrol
open Petrol.Sqlite3
open Sql
module T = Table.Choice

let of_questions ~db questions =
  Query.order_by_ Expr.[ T.position; T.id ]
  @@ Query.select
       Expr.[ T.question_id; T.label; T.id; nullable T.key ]
       ~from:T.table
  |> Query.where (one_of T.question_id questions)
  |> collect db Result.ok

let decode texts (label, (id, (key, ()))) =
  Result.map
    (fun label ->
      ({ id = Domain.Form.Choice.Id.of_int id; key; label }
        : _ Domain.Form.Choice.t))
    (Texts.decode texts label)

let insert ~db q n (c : Domain.Form.Choice.(draft t)) text =
  Query.insert ~table:T.table
    ~values:
      [
        Expr.(T.question_id := i (Domain.Form.Question.Id.to_int q));
        Expr.(T.position := i n);
        maybe T.key c.key;
        Expr.(T.label := i (Domain.Localised.Id.to_int text));
      ]
  |> exec db

let update ~db n (c : Domain.Form.Choice.(id t)) =
  Query.update ~table:T.table ~set:Expr.[ T.position := i n ]
  |> Query.where Expr.(T.id = i (Domain.Form.Choice.Id.to_int c.id))
  |> exec db

let delete ~db q ~except =
  Query.delete ~from:T.table
  |> Query.where
       Expr.(
         T.question_id = i (Domain.Form.Question.Id.to_int q)
         && not (one_of T.id (List.map Domain.Form.Choice.Id.to_int except)))
  |> exec db
