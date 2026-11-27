type t

val make : string -> string -> t
val name : t -> string
val cls : t -> [> `Class ] Tyxml.Html.attrib
val sheet : t list -> string
