type id = Id of int
type draft = unit

val id_to_int : id -> int

type 'id link = private {
  id : 'id;
  household : Household.id;
  users : User.id list;
}

val unlinked :
  Household.t -> ?except:'id link -> 'id link list -> User.id User.user list

val make : Household.t -> links:_ link list -> User.id list -> draft link option

val rescope :
  Household.t ->
  links:'id link list ->
  'id link ->
  User.id list ->
  'id link option

val with_id : 'id -> _ link -> 'id link
val stored : 'id -> Household.id -> User.id list -> 'id link
val admin : Household.t -> _ link -> bool
val household : Household.t -> _ link -> Household.t option
