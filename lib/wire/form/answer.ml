open Encoding

let prefix = "answer"

let name g q =
  String.concat "-"
    [
      prefix;
      string_of_int (Domain.User.Id.to_int g);
      string_of_int (Domain.Form.Question.Id.to_int q);
    ]

let names id = List.map (fun q -> name id (Domain.Form.Question.id q))

let addressed v =
  match String.split_on_char '-' v with
  | [ p; u; q ] when p = prefix ->
      let open Option.Syntax in
      let+ u = int_of_string_opt u and+ q = int_of_string_opt q in
      (Domain.User.Id.of_int u, Domain.Form.Question.Id.of_int q)
  | _ -> None

let decode fields user (Domain.Form.Question.Question q) =
  let name = name user q.id in
  (Question.answer_codec q.kind).decode (Decode.values fields name)
  |> Result.map_error (fun e -> Error.one name (Invalid e))
  |> Result.map (fun value ->
      Domain.Form.Answer.Answer { user; question = q.id; kind = q.kind; value })

let encode answers =
  List.concat_map
    (fun (Domain.Form.Answer.Answer a) ->
      List.map
        (fun v -> (name a.user a.question, v))
        ((Question.answer_codec a.kind).encode a.value))
    answers

let read questions user question values =
  match
    List.find_opt (fun q -> Domain.Form.Question.id q = question) questions
  with
  | Some (Domain.Form.Question.Question q) ->
      (Question.answer_codec q.kind).decode values
      |> Result.map (fun value ->
          Domain.Form.Answer.Answer { user; question; kind = q.kind; value })
  | None -> Error "unknown question"

let form users questions =
  Field.strict
    (List.concat_map (fun u -> names u questions) users)
    (fun fields ->
      Decode.all
        (List.concat_map (fun u -> List.map (decode fields u) questions) users))

let answered (fields_of_user, user) id questions =
  Field.strict
    (fields_of_user @ names id questions)
    (fun fields ->
      let open Decode in
      let+ user = user fields
      and+ answers = all (List.map (decode fields id) questions) in
      (user, answers))

let profile id = answered (User.Model.names, User.parse) id

let changes editable id =
  answered (User.names editable, User.changes editable) id
