type id = Id of int
type draft = unit

val id_to_int : id -> int

type ('c, _) kind =
  | One : 'c Choice.t Proof.Lists.non_empty -> ('c, Choice.id) kind
  | Many : 'c Choice.t Proof.Lists.non_empty -> ('c, Choice.id list) kind
  | Free : ('c, Text.t option) kind
  | Photos : ('c, Photo.id list) kind

val choices : ('c, _) kind -> 'c Choice.t list
val kept : (Choice.id option, 'a) kind -> (Choice.id, 'a) kind option

type refusal = Missing | Too_many | Unknown of Choice.id

val accept : (Choice.id, 'a) kind -> Choice.id list -> ('a, refusal) result
val chosen : (_, 'a) kind -> 'a -> Choice.id list

type ('id, 'c) t = private
  | Question : {
      id : 'id;
      builtin : string option;
      prompt : Text.t Localised.t;
      kind : ('c, 'a) kind;
    }
      -> ('id, 'c) t

val make :
  ?builtin:string -> Text.t Localised.t -> ('c, _) kind -> (draft, 'c) t

val revise :
  ('id, Choice.id) t -> (_, Choice.draft) t -> ('id, Choice.id option) t

val update :
  Language.t ->
  ('id, Choice.id) t ->
  (_, Choice.id option) t ->
  ('id, Choice.id option) t

val with_id : 'id -> (_, 'c) t -> ('id, 'c) t
val id : ('id, _) t -> 'id
val builtin : _ t -> string option
val prompt : _ t -> Text.t Localised.t
