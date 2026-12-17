type 'a non_empty = private { head : 'a; tail : 'a list }

val make : 'a -> 'a list -> 'a non_empty
val singleton : 'a -> 'a non_empty
val of_list : 'a list -> 'a non_empty option
val to_list : 'a non_empty -> 'a list
val append : 'a non_empty -> 'a non_empty -> 'a non_empty
val map : ('a -> 'b) -> 'a non_empty -> 'b non_empty
val concat_map : ('a -> 'b non_empty) -> 'a non_empty -> 'b non_empty
val length : 'a non_empty -> int
val group : ('a -> 'k) -> 'a list -> 'a non_empty list

type 'a focus

val first : 'a non_empty -> 'a focus
val last : 'a non_empty -> 'a focus
val here : 'a focus -> 'a
val set : 'a -> 'a focus -> 'a focus
val next : 'a focus -> 'a focus option
val previous : 'a focus -> 'a focus option
val all : 'a focus -> 'a non_empty
