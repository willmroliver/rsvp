module Id : Proof.Ints.Id

type id = Id.t
type draft = unit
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
val during : Calendar.span -> 'id t -> bool
val uploaded_by : User.id -> 'id t -> bool
val chronological : 'id t list -> 'id t list
val around : 'id t list -> 'id -> ('id t option * 'id t option) option

module Album : sig
  module Id : Proof.Ints.Id

  type id = Id.t
  type draft = unit
  type access = Hidden | Viewing | Sharing

  val accesses : access list

  type ('user, 'household, 'event, 'form) member =
    | Guest of 'user
    | Household of 'household
    | Invitees of 'event
    | Asked of 'form

  type key = (User.id, Household.id, Event_id.t, Form_id.t) member
  type audience = key User.group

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
    | Audience : audience field

  type any = Any : _ field -> any

  val all : any list
  val get : Language.t * 'id t -> 'a field -> 'a
  val update : Language.t -> 'id t -> draft t -> 'id t

  val person :
    user:User.id ->
    household:Household.id ->
    events:Event_id.t list ->
    forms:Form_id.t list ->
    key list

  val reach : key list -> 'id t -> access
end

type ('user, 'household, 'event, 'album, 'form) within =
  | Everything
  | Uploaded_by of 'user
  | Household of 'household
  | During of 'event
  | Album of 'album
  | Answered of 'form

type selection = (User.id, Household.id, Event_id.t, Album.id, Form_id.t) within
