type id = Id of int
type draft = unit

let id_to_int (Id id) = id

type 'id event = {
  id : 'id;
  venue_id : Location.id;
  times : Calendar.span;
  title : Text.t;
  body : string;
}

type _ field =
  | VenueID : Location.id field
  | Times : Calendar.span field
  | Title : Text.t field
  | Body : string field

type any = Any : _ field -> any

let all = [ Any Title; Any Times; Any VenueID; Any Body ]

let get : type a. _ event -> a field -> a =
 fun e -> function
  | VenueID -> e.venue_id
  | Times -> e.times
  | Title -> e.title
  | Body -> e.body
