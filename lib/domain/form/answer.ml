type t =
  | Answer : {
      user : User.id;
      question : Question.id;
      kind : (Choice.id, 'a) Question.kind;
      value : 'a;
    }
      -> t

let user (Answer a) = a.user
let question (Answer a) = a.question
let chosen (Answer a) = Question.chosen a.kind a.value

let wrote (Answer a) : Text.t option =
  match a.kind with Free -> a.value | One _ | Many _ | Photos -> None

let photos (Answer a) : Photo.id list =
  match a.kind with Photos -> a.value | One _ | Many _ | Free -> []

let find u q answers =
  List.find_opt (fun a -> user a = u && question a = q) answers

let to_question q answers =
  List.filter (fun a -> question a = Question.id q) answers

let by_choice (Question.Question q as question) audience answers =
  let chosen_by =
    List.filter_map
      (fun (u : _ User.t) ->
        Option.map
          (fun a -> (u, chosen a))
          (find u.id (Question.id question) answers))
      audience
  in
  List.map
    (fun (c : _ Choice.t) ->
      ( c,
        List.filter_map
          (fun (u, chosen) -> if List.mem c.id chosen then Some u else None)
          chosen_by ))
    (Question.choices q.kind)

let written question audience answers =
  List.filter_map
    (fun (u : _ User.t) ->
      Option.bind
        (find u.id (Question.id question) answers)
        (fun a -> Option.map (fun t -> (u, t)) (wrote a)))
    audience

let carry (Answer a) (Question.Question q) =
  let value : type a b.
      (Choice.id, a) Question.kind ->
      a ->
      (Choice.id, b) Question.kind ->
      b option =
   fun from v into ->
    match (from, into) with
    | Free, Free -> Some v
    | Photos, Photos -> Some v
    | _ -> Result.to_option (Question.accept into (Question.chosen from v))
  in
  Option.bind (Question.kept q.kind) (fun kind ->
      Option.map
        (fun value -> Answer { user = a.user; question = q.id; kind; value })
        (value a.kind a.value kind))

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
