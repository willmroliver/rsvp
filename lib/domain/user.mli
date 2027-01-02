module Id : Proof.Ints.Id

type id = Id.t
type sign_in = Link | Email | Passkey

val sign_ins : sign_in list

type profile = {
  first_name : Text.t;
  last_name : Text.t option;
  email : Contact.email option;
  mobile : Contact.mobile option;
  language : Language.t;
}

type role = Guest | Admin
type t = { id : id; profile : profile; role : role; sign_in : sign_in }

val id : t -> id

type admin = private id

val admin : t -> admin option

type 'key group = private Everyone | Only of 'key Proof.Lists.non_empty

val everyone : 'key group
val only : 'key Proof.Lists.non_empty -> 'key group

type _ field =
  | FirstName : Text.t field
  | LastName : Text.t option field
  | Email : Contact.email option field
  | Mobile : Contact.mobile option field
  | Language : Language.t field

type any = Any : _ field -> any

val all : any list

type change = Change : 'a field * 'a -> change

val get : profile -> 'a field -> 'a
val set : profile -> 'a field -> 'a -> profile
val editable : editor:id -> t -> any list
val revise : editor:id -> t -> change list -> profile option
val full_name : t -> string
