type t = private string

val to_string : t -> string
val with_query : (string * string) list -> t -> t

type 'a route

val pattern : _ route -> string
val link : 'a route -> 'a -> t
val parse : 'a route -> (string -> string) -> 'a option
val of_target : string -> t
val local : string -> t option
val home : unit route
val rsvp : unit route
val theme : unit route
val stylesheet : string route
val admin_users : unit route
val admin_user_new : unit route
val admin_user : Domain.User.id route
val admin_user_delete : Domain.User.id route
val admin_rsvps : unit route
