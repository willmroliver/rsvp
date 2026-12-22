module Questions = Question
module Users = User
open Domain.Form
open Encoding

let prefix = "answer"

let name g q =
  String.concat "-"
    [
      prefix;
      string_of_int (Domain.User.id_to_int g);
      string_of_int (Question.id_to_int q);
    ]

let names id = List.map (fun q -> name id (Question.id q))

let addressed v =
  match String.split_on_char '-' v with
  | [ p; u; q ] when p = prefix ->
      Option.bind (int_of_string_opt u) (fun u ->
          Option.map
            (fun q -> (Domain.User.Id u, Question.Id q))
            (int_of_string_opt q))
  | _ -> None

let decode fields user (Question.Question q) =
  let name = name user q.id in
  (Questions.answer_codec q.kind).decode (Decode.values fields name)
  |> Result.map_error (fun e -> Error.one name (Invalid e))
  |> Result.map (fun value ->
      Answer.Answer { user; question = q.id; kind = q.kind; value })

let encode answers =
  List.concat_map
    (fun (Answer.Answer a) ->
      List.map
        (fun v -> (name a.user a.question, v))
        ((Questions.answer_codec a.kind).encode a.value))
    answers

let read questions user question values =
  match List.find_opt (fun q -> Question.id q = question) questions with
  | Some (Question.Question q) ->
      (Questions.answer_codec q.kind).decode values
      |> Result.map (fun value ->
          Answer.Answer { user; question; kind = q.kind; value })
  | None -> Error "unknown question"

let form users questions =
  Field.strict
    (List.concat_map (fun u -> names u questions) users)
    (fun fields ->
      Decode.all
        (List.concat_map (fun u -> List.map (decode fields u) questions) users))

let profile id questions =
  Field.strict
    (Users.Model.names @ names id questions)
    (fun fields ->
      let open Decode in
      let+ user = Users.parse fields
      and+ answers = all (List.map (decode fields id) questions) in
      (user, answers))
