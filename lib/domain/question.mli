type id = Id of int
type draft = unit

val id_to_int : id -> int

type _ kind =
  | One : Text.t Platform.Proof.Lists.non_empty -> Text.t kind
  | Many : Text.t Platform.Proof.Lists.non_empty -> Text.t list kind
  | Free : Text.t option kind

val options : 'a kind -> Text.t list

type refusal = Missing | Too_many | Unknown of Text.t

val accept : 'a kind -> Text.t list -> ('a, refusal) result
val values : 'a kind -> 'a -> Text.t list

type 'id question = private
  | Question : {
      id : 'id;
      builtin : string option;
      prompt : Text.t;
      kind : 'a kind;
    }
      -> 'id question

val make : ?builtin:string -> Text.t -> 'a kind -> draft question
val revise : 'id question -> Text.t -> 'a kind -> 'id question
val with_id : 'id -> _ question -> 'id question
val id : 'id question -> 'id
val builtin : _ question -> string option
val prompt : _ question -> Text.t
val same : _ question -> _ question -> bool
val custom : _ question -> bool
