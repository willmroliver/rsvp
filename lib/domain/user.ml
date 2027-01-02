module Id = Proof.Ints.Id ()

type id = Id.t
type sign_in = Link | Email | Passkey

let sign_ins = [ Link; Email; Passkey ]

type profile = {
  first_name : Text.t;
  last_name : Text.t option;
  email : Contact.email option;
  mobile : Contact.mobile option;
  language : Language.t;
}

type role = Guest | Admin
type t = { id : id; profile : profile; role : role; sign_in : sign_in }

let id (u : t) = u.id

type admin = id

let admin u = match u.role with Admin -> Some u.id | Guest -> None

type 'key group = Everyone | Only of 'key Proof.Lists.non_empty

let everyone = Everyone

let only keys =
  match List.sort_uniq compare (Proof.Lists.to_list keys) with
  | k :: rest -> Only (Proof.Lists.make k rest)
  | [] -> Only keys

type _ field =
  | FirstName : Text.t field
  | LastName : Text.t option field
  | Email : Contact.email option field
  | Mobile : Contact.mobile option field
  | Language : Language.t field

type any = Any : _ field -> any

let all = [ Any FirstName; Any LastName; Any Email; Any Mobile; Any Language ]

type change = Change : 'a field * 'a -> change

let get : type a. profile -> a field -> a =
 fun p -> function
  | FirstName -> p.first_name
  | LastName -> p.last_name
  | Email -> p.email
  | Mobile -> p.mobile
  | Language -> p.language

let set : type a. profile -> a field -> a -> profile =
 fun p f v ->
  match f with
  | FirstName -> { p with first_name = v }
  | LastName -> { p with last_name = v }
  | Email -> { p with email = v }
  | Mobile -> { p with mobile = v }
  | Language -> { p with language = v }

let editable ~editor u =
  match u.sign_in with
  | Link -> all
  | (Email | Passkey) when editor = u.id ->
      List.filter (fun f -> f <> Any Email) all
  | Email | Passkey -> []

let revise ~editor u changes =
  match editable ~editor u with
  | [] -> None
  | fields ->
      Some
        (List.fold_left
           (fun p (Change (f, v)) ->
             if List.mem (Any f) fields then set p f v else p)
           u.profile changes)

let full_name u =
  String.concat " "
    (List.map Text.to_string
       (u.profile.first_name :: Option.to_list u.profile.last_name))
