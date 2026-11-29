type id = Id of int
type draft = unit

let id_to_int (Id id) = id

type owner = Profile | Event of Event.id

type 'id form = {
  id : 'id;
  owner : owner;
  builtin : string option;
  title : Text.t;
  questions : Question.id Question.question list;
}

type _ field = Title : Text.t field
type any = Any : _ field -> any

let all = [ Any Title ]
let get : type a. _ form -> a field -> a = fun f -> function Title -> f.title

type direction = Up | Down

let rec shift id direction = function
  | a :: b :: rest when direction = Down && Question.id a = id -> b :: a :: rest
  | a :: b :: rest when direction = Up && Question.id b = id -> b :: a :: rest
  | q :: rest -> q :: shift id direction rest
  | [] -> []

let custom f = Option.is_none f.builtin
let move id direction f = { f with questions = shift id direction f.questions }

let event events f =
  match f.owner with
  | Profile -> None
  | Event e -> List.find_opt (fun (x : _ Event.event) -> x.id = e) events

let owned owner forms = List.filter (fun f -> f.owner = owner) forms
let questions forms = List.concat_map (fun f -> f.questions) forms
let asked_at e forms = questions (owned (Event e) forms)
let profile forms = questions (owned Profile forms)

module Scope = struct
  type t = Event of Event.id | Form of id
end
