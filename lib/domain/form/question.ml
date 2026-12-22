module Lists = Proof.Lists

type id = Id of int
type draft = unit

let id_to_int (Id id) = id

type ('c, _) kind =
  | One : 'c Choice.t Lists.non_empty -> ('c, Choice.id) kind
  | Many : 'c Choice.t Lists.non_empty -> ('c, Choice.id list) kind
  | Free : ('c, Text.t option) kind
  | Photos : ('c, Photo.id list) kind

let choices : type c a. (c, a) kind -> c Choice.t list = function
  | One cs | Many cs -> Lists.to_list cs
  | Free | Photos -> []

let map : type c d a. (c Choice.t -> d Choice.t) -> (c, a) kind -> (d, a) kind =
 fun f -> function
  | One cs -> One (Lists.map f cs)
  | Many cs -> Many (Lists.map f cs)
  | Free -> Free
  | Photos -> Photos

let kept : type a. (Choice.id option, a) kind -> (Choice.id, a) kind option =
 fun kind ->
  let saved cs =
    Lists.of_list
      (List.filter_map
         (fun (c : _ Choice.t) -> Option.map (fun id -> { c with id }) c.id)
         (Lists.to_list cs))
  in
  match kind with
  | One cs -> Option.map (fun cs -> One cs) (saved cs)
  | Many cs -> Option.map (fun cs -> Many cs) (saved cs)
  | Free -> Some Free
  | Photos -> Some Photos

type refusal = Missing | Too_many | Unknown of Choice.id

let accept : type a.
    (Choice.id, a) kind -> Choice.id list -> (a, refusal) result =
 fun kind ids ->
  let unknown =
    List.find_opt
      (fun id ->
        not (List.exists (fun (c : _ Choice.t) -> c.id = id) (choices kind)))
      ids
  in
  match (kind, ids, unknown) with
  | _, _, Some id -> Error (Unknown id)
  | One _, [ id ], None -> Ok id
  | One _, [], None -> Error Missing
  | Many _, ids, None -> Ok ids
  | Free, [], None -> Ok None
  | Photos, [], None -> Ok []
  | (One _ | Free | Photos), _, None -> Error Too_many

let chosen : type c a. (c, a) kind -> a -> Choice.id list =
 fun kind v ->
  match kind with One _ -> [ v ] | Many _ -> v | Free | Photos -> []

type ('id, 'c) t =
  | Question : {
      id : 'id;
      builtin : string option;
      prompt : Text.t Localised.t;
      kind : ('c, 'a) kind;
    }
      -> ('id, 'c) t

let make ?builtin prompt kind = Question { id = (); builtin; prompt; kind }

let revise (Question old) (Question q) =
  let same (c : _ Choice.t) =
    Option.bind c.key (fun key ->
        List.find_opt
          (fun (o : _ Choice.t) -> o.key = Some key)
          (choices old.kind))
  in
  Question
    {
      id = old.id;
      builtin = old.builtin;
      prompt = q.prompt;
      kind =
        map
          (fun c ->
            { c with id = Option.map (fun (o : _ Choice.t) -> o.id) (same c) })
          q.kind;
    }

let update language (Question old) (Question q) =
  let same (c : _ Choice.t) =
    Option.bind c.id (fun id ->
        List.find_opt (fun (o : _ Choice.t) -> o.id = id) (choices old.kind))
  in
  Question
    {
      id = old.id;
      builtin = old.builtin;
      prompt =
        Localised.update language (Localised.get language q.prompt) old.prompt;
      kind =
        map
          (fun (c : _ Choice.t) ->
            Option.fold ~none:{ c with id = None }
              ~some:(fun (o : _ Choice.t) ->
                {
                  o with
                  id = Some o.id;
                  label =
                    Localised.update language
                      (Localised.get language c.label)
                      o.label;
                })
              (same c))
          q.kind;
    }

let with_id id (Question q) = Question { q with id }
let id (Question q) = q.id
let builtin (Question q) = q.builtin
let prompt (Question q) = q.prompt
