module Id : Proof.Ints.Id

type id = Id.t
type settings = { name : Text.t option; address : Address.complete option }
type _ field = Name : Text.t option field
type any = Any : _ field -> any

val all : any list
val get : settings -> 'a field -> 'a
val default : settings

type t = private {
  id : id;
  settings : settings;
  users : User.t Proof.Lists.non_empty;
}

val make : id -> settings -> User.t list -> t option
val update : t -> settings -> t

type removal = Emptied | Remains of t

val remove : t -> User.id -> removal option
val user : t -> User.id -> User.t option

type joining = private { household : id; profile : User.profile }

val join : t -> User.profile -> joining
val pair : t list -> ('a -> User.id) -> 'a list -> (t * 'a) list
val members : t -> User.id list -> User.t User.group option

type selection = {
  tagged : Tag.id list;
  invited : Event_id.t list;
  uninvited : Event_id.t list;
}

val everyone : selection
val users : t list -> User.t list
