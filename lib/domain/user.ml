type id = Id of int
type draft = unit

let id_to_int (Id id) = id

type 'id user = {
  id : 'id;
  first_name : Text.t;
  last_name : Text.t;
  email : Contact.email option;
  mobile : Contact.mobile option;
  address_id : Location.id option;
}

type _ field =
  | FirstName : Text.t field
  | LastName : Text.t field
  | Email : Contact.email option field
  | Mobile : Contact.mobile option field
  | AddressID : Location.id option field

type any = Any : _ field -> any

let all = [ Any FirstName; Any LastName; Any Email; Any Mobile; Any AddressID ]

let get : type a. _ user -> a field -> a =
 fun user -> function
  | FirstName -> user.first_name
  | LastName -> user.last_name
  | Email -> user.email
  | Mobile -> user.mobile
  | AddressID -> user.address_id

let full_name user =
  Text.to_string user.first_name ^ " " ^ Text.to_string user.last_name
