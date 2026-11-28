type id = Id of int
type draft = unit

let id_to_int (Id id) = id

type _ kind =
  | One : Text.t Platform.Proof.Lists.non_empty -> Text.t kind
  | Many : Text.t Platform.Proof.Lists.non_empty -> Text.t list kind
  | Free : Text.t option kind

let options : type a. a kind -> Text.t list = function
  | One os | Many os -> Platform.Proof.Lists.to_list os
  | Free -> []

type refusal = Missing | Too_many | Unknown of Text.t

let accept : type a. a kind -> Text.t list -> (a, refusal) result =
 fun kind values ->
  let unknown =
    List.find_opt (fun v -> not (List.mem v (options kind))) values
  in
  match (kind, values, unknown) with
  | (One _ | Many _), _, Some v -> Error (Unknown v)
  | One _, [ v ], None -> Ok v
  | One _, [], None -> Error Missing
  | Many _, vs, None -> Ok vs
  | Free, [], _ -> Ok None
  | Free, [ v ], _ -> Ok (Some v)
  | (One _ | Free), _, _ -> Error Too_many

let values : type a. a kind -> a -> Text.t list =
 fun kind v ->
  match kind with One _ -> [ v ] | Many _ -> v | Free -> Option.to_list v

type 'id question =
  | Question : {
      id : 'id;
      builtin : string option;
      prompt : Text.t;
      kind : 'a kind;
    }
      -> 'id question

let make ?builtin prompt kind = Question { id = (); builtin; prompt; kind }

let revise (Question q) prompt kind =
  Question { id = q.id; builtin = q.builtin; prompt; kind }

let with_id id (Question q) = Question { q with id }
let id (Question q) = q.id
let builtin (Question q) = q.builtin
let prompt (Question q) = q.prompt

let shape : type a. a kind -> [ `One | `Many | `Free ] = function
  | One _ -> `One
  | Many _ -> `Many
  | Free -> `Free

let same (Question a) (Question b) =
  a.prompt = b.prompt
  && shape a.kind = shape b.kind
  && options a.kind = options b.kind

let custom q = Option.is_none (builtin q)
