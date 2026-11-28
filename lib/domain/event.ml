type id = Id of int
type draft = unit

let id_to_int (Id id) = id

type 'id event = {
  id : 'id;
  title : Text.t;
  schedule : Calendar.span;
  venue : Text.t;
  address : Address.complete Address.t;
  description : string;
}

type _ field =
  | Title : Text.t field
  | Schedule : Calendar.span field
  | Venue : Text.t field
  | Description : string field

type any = Any : _ field -> any

let all = [ Any Title; Any Schedule; Any Venue; Any Description ]

let get : type a. _ event -> a field -> a =
 fun e -> function
  | Title -> e.title
  | Schedule -> e.schedule
  | Venue -> e.venue
  | Description -> e.description
