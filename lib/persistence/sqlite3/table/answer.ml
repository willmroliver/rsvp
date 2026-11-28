open Petrol
open Petrol.Sqlite3
open Sql
module D = Domain
module Errors = Platform.Encoding.Error

let table, Expr.[ user_id; question_id; value ] =
  VersionedSchema.declare_table Version.schema ~name:"answer"
    ~constraints:[ Schema.table_primary_key [ "user_id"; "question_id" ] ]
    Schema.
      [
        field "user_id"
          ~constraints:[ not_null (); cascade User.table User.id ]
          ~ty:Type.int;
        field "question_id"
          ~constraints:[ not_null (); cascade Question.table Question.id ]
          ~ty:Type.int;
        field "value" ~constraints:[ not_null () ] ~ty:Type.text;
      ]

let read ~db questions where =
  let asked (_, (q, _)) =
    List.exists (fun x -> D.Question.id_to_int (D.Question.id x) = q) questions
  in
  let decode (u, (q, (v, ()))) =
    Wire.Rsvp.read questions (D.User.Id u) (D.Question.Id q) v
    |> Result.map_error (fun m -> Errors.one "value" (Invalid m))
  in
  let* rows =
    Query.select Expr.[ user_id; question_id; value ] ~from:table
    |> where |> collect db Result.ok
  in
  Lwt.return
    (Platform.Encoding.Decode.all (List.map decode (List.filter asked rows))
    |> corrupt)

let all ~db questions = read ~db questions Fun.id

let of_users ~db questions users =
  read ~db questions (Query.where Expr.(in_ user_id users))

let of_question ~db q =
  read ~db [ q ]
    (Query.where
       Expr.(question_id = i (D.Question.id_to_int (D.Question.id q))))

let delete ~db u q =
  Query.delete ~from:table
  |> Query.where
       Expr.(
         user_id = i (D.User.id_to_int u)
         && question_id = i (D.Question.id_to_int (D.Question.id q)))
  |> exec db

let delete_within ~db u questions =
  Query.delete ~from:table
  |> Query.where
       Expr.(user_id = i (D.User.id_to_int u) && in_ question_id questions)
  |> exec db

let prune ~db ~users ~questions =
  Query.delete ~from:table
  |> Query.where Expr.(in_ user_id users && in_ question_id questions)
  |> exec db

let insert ~db answers =
  each
    (fun (D.Answer.Answer a) ->
      Query.insert ~table
        ~values:
          Expr.
            [
              user_id := i (D.User.id_to_int a.user);
              question_id := i (D.Question.id_to_int a.question);
              value := s ((Wire.Question.stored a.kind).encode a.value);
            ]
      |> exec db)
    (List.filter
       (fun (D.Answer.Answer a) -> D.Question.values a.kind a.value <> [])
       answers)
