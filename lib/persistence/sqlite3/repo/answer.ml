open Petrol
open Petrol.Sqlite3
open Sql
module T = Table.Answer
module Errors = Encoding.Error
module Photos = Table.Answer_photo

let read ~db questions ?users () =
  let where_asked users_column question_column query =
    query
    |> Query.where
         Expr.(
           Option.fold ~none:true_
             ~some:(fun us ->
               one_of users_column (List.map Domain.User.Id.to_int us))
             users
           && one_of question_column
                (List.map
                   (fun q ->
                     Domain.Form.Question.Id.to_int (Domain.Form.Question.id q))
                   questions))
  in
  let decode (rows : _ Proof.Lists.non_empty) =
    let u, (q, _) = rows.head in
    Wire.Form.Answer.stored questions (Domain.User.Id.of_int u)
      (Domain.Form.Question.Id.of_int q)
      (List.map (fun (_, (_, v)) -> v) (Proof.Lists.to_list rows))
    |> Result.map_error (fun m -> Errors.one "value" (Invalid m))
  in
  let* given =
    Query.select
      Expr.[ T.user_id; T.question_id; nullable T.choice; nullable T.value ]
      ~from:T.table
    |> where_asked T.user_id T.question_id
    |> collect db (fun (u, (q, (chosen, (written, ())))) ->
        Ok
          ( u,
            ( q,
              Option.fold ~none:(opt written)
                ~some:(fun c ->
                  Wire.Form.Question.choice_codec.encode
                    (Domain.Form.Choice.Id.of_int c))
                chosen ) ))
  in
  let* photos =
    Query.select
      Expr.[ Photos.user_id; Photos.question_id; Photos.photo_id ]
      ~from:Photos.table
    |> where_asked Photos.user_id Photos.question_id
    |> collect db (fun (u, (q, (p, ()))) ->
        Ok
          ( u,
            (q, Wire.Form.Question.photo_codec.encode (Domain.Photo.Id.of_int p))
          ))
  in
  Lwt.return
    (Encoding.Decode.all
       (List.map decode
          (Proof.Lists.group
             (fun (u, (q, _)) -> (u, q))
             (List.sort
                (fun (a, (b, _)) (c, (d, _)) -> compare (a, b) (c, d))
                (given @ photos))))
    |> corrupt)

let list ~db questions = read ~db questions ()
let of_users ~db questions users = read ~db questions ~users ()
let of_question ~db q = read ~db [ q ] ()

let insert ~db answers =
  let* () =
    Port.each
      (fun (Domain.Form.Answer.Answer a as answer) ->
        Port.each
          (fun given ->
            Query.insert ~table:T.table
              ~values:
                (Expr.(T.user_id := i (Domain.User.Id.to_int a.user))
                :: Expr.(
                     T.question_id :=
                       i (Domain.Form.Question.Id.to_int a.question))
                :: given)
            |> exec db)
          (List.map
             (fun c ->
               [ Expr.(T.choice := i (Domain.Form.Choice.Id.to_int c)) ])
             (Domain.Form.Answer.chosen answer)
          @ List.map
              (fun t -> [ Expr.(T.value := s (Domain.Text.to_string t)) ])
              (Option.to_list (Domain.Form.Answer.text answer))))
      answers
  in
  Port.each
    (fun (Domain.Form.Answer.Answer a as answer) ->
      Port.each
        (fun p ->
          Query.insert ~table:Photos.table
            ~values:
              Expr.
                [
                  Photos.user_id := i (Domain.User.Id.to_int a.user);
                  Photos.question_id :=
                    i (Domain.Form.Question.Id.to_int a.question);
                  Photos.photo_id := i (Domain.Photo.Id.to_int p);
                ]
          |> exec db)
        (List.sort_uniq compare (Domain.Form.Answer.photos answer)))
    answers

let delete ~db u q =
  let* () =
    Query.delete ~from:T.table
    |> Query.where
         Expr.(
           T.user_id = i (Domain.User.Id.to_int u)
           && T.question_id
              = i (Domain.Form.Question.Id.to_int (Domain.Form.Question.id q)))
    |> exec db
  in
  Query.delete ~from:Photos.table
  |> Query.where
       Expr.(
         Photos.user_id = i (Domain.User.Id.to_int u)
         && Photos.question_id
            = i (Domain.Form.Question.Id.to_int (Domain.Form.Question.id q)))
  |> exec db

let delete_within ~db users questions =
  let* () =
    Query.delete ~from:T.table
    |> Query.where
         Expr.(
           one_of T.user_id (List.map Domain.User.Id.to_int users)
           && in_ T.question_id questions)
    |> exec db
  in
  Query.delete ~from:Photos.table
  |> Query.where
       Expr.(
         one_of Photos.user_id (List.map Domain.User.Id.to_int users)
         && in_ Photos.question_id questions)
  |> exec db
