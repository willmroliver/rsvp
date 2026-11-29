type t =
  | Answer : {
      user : User.id;
      question : Question.id;
      kind : 'a Question.kind;
      value : 'a;
    }
      -> t

let user (Answer a) = a.user
let question (Answer a) = a.question
let values (Answer a) = Question.values a.kind a.value

let chosen (Answer a) : Text.t list =
  match a.kind with One _ -> [ a.value ] | Many _ -> a.value | Free -> []

let wrote (Answer a) : Text.t option =
  match a.kind with Free -> a.value | One _ | Many _ -> None

let find u q answers =
  List.find_opt (fun a -> user a = u && question a = q) answers

let to_question q answers =
  List.filter (fun a -> question a = Question.id q) answers

let by_option (Question.Question q as question) audience answers =
  let chosen_by =
    List.filter_map
      (fun (u : _ User.t) ->
        Option.map
          (fun a -> (u, chosen a))
          (find u.id (Question.id question) answers))
      audience
  in
  List.map
    (fun o ->
      ( o,
        List.filter_map
          (fun (u, chosen) -> if List.mem o chosen then Some u else None)
          chosen_by ))
    (Question.options q.kind)

let written question audience answers =
  List.filter_map
    (fun (u : _ User.t) ->
      Option.bind
        (find u.id (Question.id question) answers)
        (fun a -> Option.map (fun t -> (u, t)) (wrote a)))
    audience

let carry (Answer a) (Question.Question q) =
  Question.accept q.kind (Question.values a.kind a.value)
  |> Result.to_option
  |> Option.map (fun value ->
      Answer { user = a.user; question = q.id; kind = q.kind; value })

let migrate answers question =
  List.partition_map
    (fun a ->
      match carry a question with Some a -> Either.Left a | None -> Right a)
    answers

type revision = Save of t list | Lossy of t list

let revise answers question ~confirmed =
  match migrate answers question with
  | _, [] -> Save []
  | _, lost -> if confirmed then Save lost else Lossy lost

let of_users users answers =
  List.filter (fun a -> List.mem (user a) users) answers

let of_user u answers = List.filter (fun a -> user a = u) answers
