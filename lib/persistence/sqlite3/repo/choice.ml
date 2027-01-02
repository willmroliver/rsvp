open Petrol
open Petrol.Sqlite3
open Sql
open Table.Choice

let of_questions ~db questions =
  Query.order_by_ Expr.[ position; id ]
  @@ Query.select Expr.[ question_id; label; id; nullable key ] ~from:table
  |> Query.where (one_of question_id questions)
  |> collect db Result.ok

let decode texts (text, (n, (named, ()))) =
  Result.map
    (fun label ->
      ({ id = Domain.Form.Choice.Id.of_int n; key = named; label }
        : _ Domain.Form.Choice.t))
    (Texts.decode texts text)

let insert ~db q n (c : Domain.Form.Choice.(draft t)) text =
  Query.insert ~table
    ~values:
      [
        Expr.(question_id := i (Domain.Form.Question.Id.to_int q));
        Expr.(position := i n);
        maybe key c.key;
        Expr.(label := i (Domain.Localised.Id.to_int text));
      ]
  |> exec db

let update ~db n (c : Domain.Form.Choice.(id t)) =
  Query.update ~table ~set:Expr.[ position := i n ]
  |> Query.where Expr.(id = i (Domain.Form.Choice.Id.to_int c.id))
  |> exec db

let delete ~db q ~except =
  Query.delete ~from:table
  |> Query.where
       Expr.(
         question_id = i (Domain.Form.Question.Id.to_int q)
         && not (one_of id (List.map Domain.Form.Choice.Id.to_int except)))
  |> exec db
