open Petrol
open Petrol.Sqlite3
open Sql
open Table.Answer
module D = Domain
module Errors = Platform.Encoding.Error

type db = Caqti_lwt.connection

let read ~db questions where =
  let asked (_, (q, _)) =
    List.exists
      (fun x -> D.Form.Question.id_to_int (D.Form.Question.id x) = q)
      questions
  in
  let encode (_, (_, (chosen, (written, ())))) =
    Option.fold ~none:(opt written)
      ~some:(fun c ->
        Wire.Form.Question.choice_codec.encode (D.Form.Choice.Id c))
      chosen
  in
  let decode (rows : _ Platform.Proof.Lists.non_empty) =
    let u, (q, _) = rows.head in
    Wire.Form.Answer.read questions (D.User.Id u) (D.Form.Question.Id q)
      (List.map encode (Platform.Proof.Lists.to_list rows))
    |> Result.map_error (fun m -> Errors.one "value" (Invalid m))
  in
  let* rows =
    Query.select
      Expr.[ user_id; question_id; nullable choice; nullable value ]
      ~from:table
    |> where |> collect db Result.ok
  in
  Lwt.return
    (Platform.Encoding.Decode.all
       (List.map decode
          (Platform.Proof.Lists.group
             (fun (u, (q, _)) -> (u, q))
             (List.filter asked rows)))
    |> corrupt)

let list ~db questions = read ~db questions Fun.id

let of_users ~db questions users =
  read ~db questions
    (Query.where (one_of user_id (List.map D.User.id_to_int users)))

let of_question ~db q =
  read ~db [ q ]
    (Query.where
       Expr.(question_id = i (D.Form.Question.id_to_int (D.Form.Question.id q))))

let insert ~db answers =
  each
    (fun (D.Form.Answer.Answer a as answer) ->
      each
        (fun given ->
          Query.insert ~table
            ~values:
              (Expr.(user_id := i (D.User.id_to_int a.user))
              :: Expr.(question_id := i (D.Form.Question.id_to_int a.question))
              :: given)
          |> exec db)
        (List.map
           (fun c -> [ Expr.(choice := i (D.Form.Choice.id_to_int c)) ])
           (D.Form.Answer.chosen answer)
        @ List.map
            (fun t -> [ Expr.(value := s (D.Text.to_string t)) ])
            (Option.to_list (D.Form.Answer.wrote answer))))
    answers

let delete ~db u q =
  Query.delete ~from:table
  |> Query.where
       Expr.(
         user_id = i (D.User.id_to_int u)
         && question_id = i (D.Form.Question.id_to_int (D.Form.Question.id q)))
  |> exec db

let delete_within ~db users questions =
  Query.delete ~from:table
  |> Query.where
       Expr.(
         one_of user_id (List.map D.User.id_to_int users)
         && in_ question_id questions)
  |> exec db
