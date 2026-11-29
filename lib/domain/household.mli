type id = Id of int

val id_to_int : id -> int

module Seats : Platform.Proof.Ints.S

type settings = {
  name : Text.t option;
  seats : Seats.t;
  address : Address.complete Address.t option;
}

type _ field = Name : Text.t option field | Seats : Seats.t field
type any = Any : _ field -> any

val all : any list
val get : settings -> 'a field -> 'a
val default : settings

type t = private {
  id : id;
  settings : settings;
  users : User.id User.t Platform.Proof.Lists.non_empty;
}

val make : id -> settings -> User.id User.t list -> t option
val size : t -> int
val solo : t -> bool
val full : t -> bool
val update : t -> settings -> t option
val only : t -> User.id list -> t option

type removal = Emptied | Remains of t

val remove : t -> User.id -> removal option
val user : t -> User.id -> User.id User.t option

type joining = private { household : id; user : User.draft User.t }

val join : t -> User.draft User.t -> joining option
val within : t list -> ('a -> User.id) -> 'a list -> (t * 'a) list
val users : t list -> User.id User.t list
