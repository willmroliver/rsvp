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

let to_question q answers =
  List.filter (fun a -> question a = Question.id q) answers

let by_option (Question.Question q as question) answers =
  let given = to_question question answers in
  List.map
    (fun o ->
      ( o,
        List.filter_map
          (fun a -> if List.mem o (chosen a) then Some (user a) else None)
          given ))
    (Question.options q.kind)

let written question answers =
  List.filter_map
    (fun a -> Option.map (fun t -> (user a, t)) (wrote a))
    (to_question question answers)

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

let find u q answers =
  List.find_opt (fun a -> user a = u && question a = q) answers
