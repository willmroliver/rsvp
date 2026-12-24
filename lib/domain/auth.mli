type id = Id of int
type draft = unit

val id_to_int : id -> int

type 'id link = private {
  id : 'id;
  household : Household.id;
  users : User.(id t) Proof.Lists.non_empty;
}

val unlinked :
  Household.t -> ?except:'id link -> 'id link list -> User.(id t) list

val make : Household.t -> links:_ link list -> User.id list -> draft link option

val rescope :
  Household.t ->
  links:'id link list ->
  'id link ->
  User.id list ->
  'id link option

val ids : _ link -> User.id list
val user : _ link -> User.id -> User.(id t) option
val language : _ link -> Language.t option

type proof = Link | Email | Passkey of Passkey.id

val admit : proof -> 'id User.t -> 'id User.t option
val with_id : 'id -> _ link -> 'id link
val stored : 'id -> Household.id -> User.(id t) list -> 'id link option
