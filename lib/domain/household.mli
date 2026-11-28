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
  users : User.id User.user Platform.Proof.Lists.non_empty;
  invited : Event.id list;
}

val make : id -> settings -> User.id User.user list -> Event.id list -> t option
val size : t -> int
val solo : t -> bool
val full : t -> bool
val update : t -> settings -> t option
val only : t -> User.id list -> t option

type removal = Emptied | Remains of t

val remove : t -> User.id -> removal option
val invited_events : t -> Event.id Event.event list -> Event.id Event.event list
val user : t -> User.id -> User.id User.user option

type joining = private { household : id; user : User.draft User.user }

val join : t -> User.draft User.user -> joining option
val find : t list -> User.id -> User.id User.user option
