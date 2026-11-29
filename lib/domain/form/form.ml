module Question = Question
module Answer = Answer
module Choice = Choice

type id = Id of int
type draft = unit

let id_to_int (Id id) = id

type 'id t = {
  id : 'id;
  builtin : string option;
  title : Text.t Localised.t;
  questions : (Question.id, Choice.id) Question.t list;
}

type _ field = Title : Text.t field
type any = Any : _ field -> any

let all = [ Any Title ]

let get : type a. Language.t * _ t -> a field -> a =
 fun (language, f) -> function Title -> Localised.get language f.title

type direction = Up | Down

let rec shift id direction = function
  | a :: b :: rest when direction = Down && Question.id a = id -> b :: a :: rest
  | a :: b :: rest when direction = Up && Question.id b = id -> b :: a :: rest
  | q :: rest -> q :: shift id direction rest
  | [] -> []

let move id direction f = { f with questions = shift id direction f.questions }
let questions forms = List.concat_map (fun f -> f.questions) forms
