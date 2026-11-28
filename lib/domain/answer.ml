type t =
  | Answer : {
      guest : Guest.id;
      question : Question.id;
      kind : 'a Question.kind;
      value : 'a;
    }
      -> t

let guest (Answer a) = a.guest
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
          (fun a -> if List.mem o (chosen a) then Some (guest a) else None)
          given ))
    (Question.options q.kind)

let written question answers =
  List.filter_map
    (fun a -> Option.map (fun t -> (guest a, t)) (wrote a))
    (to_question question answers)

let carry (Answer a) (Question.Question q) =
  Question.accept q.kind (Question.values a.kind a.value)
  |> Result.to_option
  |> Option.map (fun value ->
      Answer { guest = a.guest; question = q.id; kind = q.kind; value })

let migrate answers question =
  List.partition_map
    (fun a ->
      match carry a question with Some a -> Either.Left a | None -> Right a)
    answers
