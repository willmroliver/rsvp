type id = Id of int
type draft = unit

let id_to_int (Id id) = id

type 'id guest = {
  id : 'id;
  first_name : Text.t;
  last_name : Text.t;
  email : Contact.email option;
  mobile : Contact.mobile option;
}

type _ field =
  | FirstName : Text.t field
  | LastName : Text.t field
  | Email : Contact.email option field
  | Mobile : Contact.mobile option field

type any = Any : _ field -> any

let all = [ Any FirstName; Any LastName; Any Email; Any Mobile ]

let get : type a. _ guest -> a field -> a =
 fun guest -> function
  | FirstName -> guest.first_name
  | LastName -> guest.last_name
  | Email -> guest.email
  | Mobile -> guest.mobile

let full_name g = Text.to_string g.first_name ^ " " ^ Text.to_string g.last_name
