open Domain.Question
open Petrol
open Petrol.Sqlite3
open Common

let by_id q = Expr.(Form.question_id = i (id_to_int q))
let content q = assignments Form.question_columns (Wire.Question.encode q)

module Repo = struct
  type db = Caqti_lwt.connection

  let insert ~db form q =
    transaction db (fun () ->
        let* siblings =
          Form.select_questions ()
          |> Query.where (Form.in_form form)
          |> collect db Form.question
        in
        Query.insert ~table:Form.questions
          ~values:
            (Expr.(Form.form_id := i (Domain.Form.id_to_int form))
             :: Expr.(Form.position := i (List.length siblings))
             :: Option.fold ~none:[]
                  ~some:(fun name -> [ Expr.(Form.question_builtin := s name) ])
                  (builtin q)
            @ content q)
        |> Common.insert db
        |> Lwt_result.map (fun i -> Id i))

  let get ~db q =
    Form.select_questions () |> Query.where (by_id q) |> find db Form.question

  let form ~db q =
    Query.select Expr.[ Form.form_id ] ~from:Form.questions
    |> Query.where (by_id q)
    |> find db (fun (f, ()) -> Ok (Domain.Form.Id f))

  let all ~db = Form.select_questions () |> collect db Form.question

  let builtin ~db form name =
    Form.select_questions ()
    |> Query.where Expr.(Form.in_form form && Form.question_builtin = s name)
    |> collect db Form.question
    |> Lwt_result.map (fun l -> List.nth_opt l 0)

  let reorder ~db questions =
    transaction db (fun () ->
        each
          (fun (n, q) ->
            Query.update ~table:Form.questions
              ~set:Expr.[ Form.position := i n ]
            |> Query.where (by_id (id q))
            |> exec db)
          (List.mapi (fun n q -> (n, q)) questions))

  let revise ~db q =
    Query.update ~table:Form.questions ~set:(content q)
    |> Query.where (by_id (id q))
    |> exec db

  let delete ~db q =
    Query.delete ~from:Form.questions |> Query.where (by_id q) |> exec db
end
