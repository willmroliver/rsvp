type id = Id of int
type draft = unit

val id_to_int : id -> int

type size = Xs | Sm | Md | Lg | Xl

val sizes : size list
val edge : size -> int option

type format = Jpeg | Heic | Png | Webp | Avif

val formats : format list

type dims = { width : int; height : int }
type digest = private string

val digest : string -> digest option
val fit : size -> dims -> dims

type 'id t = {
  id : 'id;
  digest : digest;
  uploader : User.id option;
  format : format;
  dims : dims;
  taken : Calendar.datetime option;
  caption : Text.t option;
}

type _ field = Caption : Text.t option field
type any = Any : _ field -> any

val all : any list
val get : 'id t -> 'a field -> 'a
val during : Calendar.span -> 'id t -> 'id t option
val uploaded_by : User.id -> 'id t -> 'id t option
val chronological : 'id t list -> 'id t list
val around : 'id t list -> 'id -> ('id t option * 'id t option) option

module Album : sig
  type id = Id of int
  type draft = unit

  val id_to_int : id -> int

  type access = Hidden | Viewing | Sharing

  val accesses : access list

  type ('user, 'household, 'event, 'form) member =
    | User of 'user
    | Household of 'household
    | Event of 'event
    | Form of 'form

  type group = (User.id, Household.id, Event.id, Form.id) member
  type audience = private Everyone | Only of group Proof.Lists.non_empty

  val audience : group list -> audience
  val groups : audience -> group list

  type 'id t = {
    id : 'id;
    title : Text.t Localised.t;
    description : Text.t Localised.t option;
    audience : audience;
    access : access;
  }

  type _ field =
    | Title : Text.t field
    | Description : Text.t option field
    | Access : access field
    | Audience : group list field

  type any = Any : _ field -> any

  val all : any list
  val get : Language.t * 'id t -> 'a field -> 'a
  val update : Language.t -> 'id t -> draft t -> 'id t

  val person :
    user:User.id ->
    household:Household.id ->
    events:Event.id list ->
    forms:Form.id list ->
    group list

  val reaches : group list -> 'id t -> 'id t option
  val sharing : 'id t -> 'id t option
end

type ('user, 'household, 'event, 'album) within =
  | Everything
  | Uploaded_by of 'user
  | Household of 'household
  | During of 'event
  | Album of 'album

type selection = (User.id, Household.id, Event.id, Album.id) within
