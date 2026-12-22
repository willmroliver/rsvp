type t = private string

val to_string : t -> string
val absolute : Uri.t -> t -> Uri.t
val with_query : (string * string) list -> t -> t
val with_fragment : string -> t -> t
val under : string list -> t -> t

type _ route =
  | Static : string list -> unit route
  | Param : {
      before : string list;
      after : string list;
      print : 'a -> string;
      read : string -> 'a option;
    }
      -> 'a route

val pattern : _ route -> string
val link : 'a route -> 'a -> t
val parse : 'a route -> (string -> string) -> 'a option
val of_target : string -> t
val local : string -> t option
val within : t -> t -> bool
val sprite : string route
val static : string -> string route

val id_param :
  to_int:('a -> int) ->
  of_int:(int -> 'a) ->
  string list ->
  string list ->
  'a route
