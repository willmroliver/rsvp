open Petrol
open Petrol.Sqlite3
open Sql
open Table.Choice
module D = Domain

type db = Caqti_lwt.connection

let of_questions ~db questions =
  Query.order_by_ Expr.[ position; id ]
  @@ Query.select Expr.[ question_id; label; id; nullable key ] ~from:table
  |> Query.where (one_of question_id questions)
  |> collect db Result.ok

let decode texts (text, (n, (named, ()))) =
  Result.map
    (fun label ->
      ({ id = D.Form.Choice.Id n; key = named; label } : _ D.Form.Choice.t))
    (Texts.find texts text)

let insert ~db q n (c : D.Form.Choice.draft D.Form.Choice.t) text =
  Query.insert ~table
    ~values:
      [
        Expr.(question_id := i (D.Form.Question.id_to_int q));
        Expr.(position := i n);
        maybe key c.key;
        Expr.(label := i (D.Localised.id_to_int text));
      ]
  |> exec db

let update ~db n (c : D.Form.Choice.id D.Form.Choice.t) =
  Query.update ~table ~set:Expr.[ position := i n ]
  |> Query.where Expr.(id = i (D.Form.Choice.id_to_int c.id))
  |> exec db

let delete ~db q ~except =
  Query.delete ~from:table
  |> Query.where
       Expr.(
         question_id = i (D.Form.Question.id_to_int q)
         && not (one_of id (List.map D.Form.Choice.id_to_int except)))
  |> exec db
