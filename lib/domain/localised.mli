module Id : Proof.Ints.Id

type id = Id.t
type 'a translation = { text : 'a; stale : bool }

type 'a t = private {
  source : Language.t * 'a;
  translations : (Language.t * 'a translation) list;
}

val make : Language.t -> 'a -> 'a t
val get : Language.t -> 'a t -> 'a
val update : Language.t -> 'a -> 'a t -> 'a t
val translate : Language.t -> 'a -> 'a t -> 'a t

type status = Untranslated | Stale | Translated

val statuses : status list
val status : 'a t -> status
val stored : Language.t -> (Language.t * 'a translation) list -> 'a t option

type ('id, 'a) text = { id : 'id; text : 'a t }

type use =
  | Event_title
  | Event_description
  | Form_title
  | Question_prompt
  | Choice_label
  | Mail_subject
  | Mail_text
  | Album_title
  | Album_description
