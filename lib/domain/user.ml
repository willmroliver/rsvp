type id = Id of int
type draft = unit

let id_to_int (Id id) = id

type sign_in = Link | Email | Passkey

let sign_ins = [ Link; Email; Passkey ]

type 'id t = {
  id : 'id;
  first_name : Text.t;
  last_name : Text.t;
  email : Contact.email option;
  mobile : Contact.mobile option;
  language : Language.t;
  admin : bool;
  sign_in : sign_in;
}

let id (u : _ t) = u.id

type _ field =
  | FirstName : Text.t field
  | LastName : Text.t field
  | Email : Contact.email option field
  | Mobile : Contact.mobile option field
  | Language : Language.t field

type any = Any : _ field -> any

let all = [ Any FirstName; Any LastName; Any Email; Any Mobile; Any Language ]

let get : type a. _ t -> a field -> a =
 fun user -> function
  | FirstName -> user.first_name
  | LastName -> user.last_name
  | Email -> user.email
  | Mobile -> user.mobile
  | Language -> user.language

let editable ~by u =
  match u.sign_in with
  | Link -> all
  | (Email | Passkey) when by = u.id ->
      List.filter (fun f -> f <> Any Email) all
  | Email | Passkey -> []

let revise ~by current (draft : draft t) =
  match editable ~by current with
  | [] -> None
  | fields ->
      Some
        {
          draft with
          id = current.id;
          admin = current.admin;
          sign_in = current.sign_in;
          email =
            (if List.mem (Any Email) fields then draft.email else current.email);
        }

let full_name g = Text.to_string g.first_name ^ " " ^ Text.to_string g.last_name
