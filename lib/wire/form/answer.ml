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

let addressed users questions field =
  List.find_map
    (fun u ->
      List.find_map
        (fun (Domain.Form.Question.Question q) ->
          match q.kind with
          | Photos when name u q.id = field -> Some (u, q.id)
          | Photos | One _ | Many _ | Free -> None)
        questions)
    users

let decode fields user (Domain.Form.Question.Question q) =
  let name = name user q.id in
  (Question.answer_codec q.kind).decode (Decode.values fields name)
  |> Result.map_error (fun e -> Error.one name (Invalid e))
  |> Result.map (fun value ->
      Domain.Form.Answer.Answer { user; question = q.id; kind = q.kind; value })

let optional fields user question =
  match Decode.values fields (name user (Domain.Form.Question.id question)) with
  | [] -> Ok None
  | _ :: _ -> Result.map Option.some (decode fields user question)

let encode answers =
  List.concat_map
    (fun (Domain.Form.Answer.Answer a) ->
      List.map
        (fun v -> (name a.user a.question, v))
        ((Question.answer_codec a.kind).encode a.value))
    answers

let stored questions user question values =
  match
    List.find_opt (fun q -> Domain.Form.Question.id q = question) questions
  with
  | Some (Domain.Form.Question.Question q) ->
      (Question.answer_codec q.kind).decode values
      |> Result.map (fun value ->
          Domain.Form.Answer.Answer { user; question; kind = q.kind; value })
  | None -> Error "unknown question"

let decode_all users questions =
  Field.strict
    (List.concat_map (fun u -> names u questions) users)
    (fun fields ->
      Decode.all
        (List.concat_map (fun u -> List.map (decode fields u) questions) users))

let answered answer (fields_of_user, user) id questions =
  Field.strict
    (fields_of_user @ names id questions)
    (fun fields ->
      let open Decode in
      let+ user = user fields
      and+ answers = all (List.map (answer fields id) questions) in
      (user, List.filter_map Fun.id answers))

let profile id = answered optional (User.Model.names, User.parse) id

let changes editable id =
  answered
    (fun fields id q -> Result.map Option.some (decode fields id q))
    (User.names editable, User.changes editable)
    id
