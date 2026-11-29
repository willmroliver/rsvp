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

type 'id t = private
  | Question : {
      id : 'id;
      builtin : string option;
      prompt : Text.t;
      kind : 'a kind;
    }
      -> 'id t

val make : ?builtin:string -> Text.t -> 'a kind -> draft t
val revise : 'id t -> Text.t -> 'a kind -> 'id t
val with_id : 'id -> _ t -> 'id t
val id : 'id t -> 'id
val builtin : _ t -> string option
val prompt : _ t -> Text.t
val same : _ t -> _ t -> bool
