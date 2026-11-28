type id = Id of int

val id_to_int : id -> int

module Seats : Proof.Ints.S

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
  guests : Guest.id Guest.guest Proof.Lists.non_empty;
  invited : Event.id list;
}

val make :
  id -> settings -> Guest.id Guest.guest list -> Event.id list -> t option

val size : t -> int
val solo : t -> bool
val full : t -> bool
val update : t -> settings -> t option
val guest : t -> Guest.id -> Guest.id Guest.guest option

type joining = private { household : id; guest : Guest.draft Guest.guest }

val join : t -> Guest.draft Guest.guest -> joining option
