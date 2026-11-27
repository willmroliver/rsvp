type id = Id of int
type draft = unit

let id_to_int (Id id) = id

type 'id address = {
  id : 'id;
  line_1 : Text.t;
  line_2 : Text.t option;
  city : Text.t option;
  country : Text.t option;
  post_code : Text.t;
}

type _ field =
  | Line1 : Text.t field
  | Line2 : Text.t option field
  | City : Text.t option field
  | Country : Text.t option field
  | PostCode : Text.t field

type any = Any : _ field -> any

let all = [ Any Line1; Any Line2; Any City; Any Country; Any PostCode ]

let get : type a. _ address -> a field -> a =
 fun address -> function
  | Line1 -> address.line_1
  | Line2 -> address.line_2
  | City -> address.city
  | Country -> address.country
  | PostCode -> address.post_code
