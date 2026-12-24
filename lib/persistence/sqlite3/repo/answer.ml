open Petrol
open Petrol.Sqlite3
open Sql
open Table.Answer
module Errors = Encoding.Error
module Photos = Table.Answer_photo

let read ~db questions ?users ?question () =
  let asked (_, (q, _)) =
    List.exists
      (fun x -> Domain.Form.Question.Id.to_int (Domain.Form.Question.id x) = q)
      questions
  in
  let within users_column question_column query =
    query
    |> Query.where
         Expr.(
           Option.fold ~none:true_
             ~some:(fun us ->
               one_of users_column (List.map Domain.User.Id.to_int us))
             users
           && Option.fold ~none:true_
                ~some:(fun q ->
                  question_column
                  = i
                      (Domain.Form.Question.Id.to_int
                         (Domain.Form.Question.id q)))
                question)
  in
  let decode (rows : _ Proof.Lists.non_empty) =
    let u, (q, _) = rows.head in
    Wire.Form.Answer.read questions (Domain.User.Id.of_int u)
      (Domain.Form.Question.Id.of_int q)
      (List.map (fun (_, (_, v)) -> v) (Proof.Lists.to_list rows))
    |> Result.map_error (fun m -> Errors.one "value" (Invalid m))
  in
  let* given =
    Query.select
      Expr.[ user_id; question_id; nullable choice; nullable value ]
      ~from:table
    |> within user_id question_id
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
    |> within Photos.user_id Photos.question_id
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
             (List.filter asked
                (List.sort
                   (fun (a, (b, _)) (c, (d, _)) -> compare (a, b) (c, d))
                   (given @ photos)))))
    |> corrupt)

let list ~db questions = read ~db questions ()
let of_users ~db questions users = read ~db questions ~users ()
let of_question ~db q = read ~db [ q ] ~question:q ()

let insert ~db answers =
  let* () =
    Port.each
      (fun (Domain.Form.Answer.Answer a as answer) ->
        Port.each
          (fun given ->
            Query.insert ~table
              ~values:
                (Expr.(user_id := i (Domain.User.Id.to_int a.user))
                :: Expr.(
                     question_id :=
                       i (Domain.Form.Question.Id.to_int a.question))
                :: given)
            |> exec db)
          (List.map
             (fun c -> [ Expr.(choice := i (Domain.Form.Choice.Id.to_int c)) ])
             (Domain.Form.Answer.chosen answer)
          @ List.map
              (fun t -> [ Expr.(value := s (Domain.Text.to_string t)) ])
              (Option.to_list (Domain.Form.Answer.wrote answer))))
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
    Query.delete ~from:table
    |> Query.where
         Expr.(
           user_id = i (Domain.User.Id.to_int u)
           && question_id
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
    Query.delete ~from:table
    |> Query.where
         Expr.(
           one_of user_id (List.map Domain.User.Id.to_int users)
           && in_ question_id questions)
    |> exec db
  in
  Query.delete ~from:Photos.table
  |> Query.where
       Expr.(
         one_of Photos.user_id (List.map Domain.User.Id.to_int users)
         && in_ Photos.question_id questions)
  |> exec db
