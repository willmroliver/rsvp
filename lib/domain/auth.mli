module Id : Proof.Ints.Id

type id = Id.t
type draft = unit

type 'id link = private {
  id : 'id;
  household : Household.id;
  users : User.t Proof.Lists.non_empty;
}

val unlinked : Household.t -> ?except:'id link -> 'id link list -> User.t list
val make : Household.t -> links:_ link list -> User.id list -> draft link option

val rescope :
  Household.t ->
  links:'id link list ->
  'id link ->
  User.id list ->
  'id link option

val ids : _ link -> User.id list
val user : _ link -> User.id -> User.t option
val language : _ link -> Language.t option

type proof = Link | Email | Passkey of Passkey.id
type admission = Admitted | Moved_on

val admit : proof -> User.t -> admission
val with_id : 'id -> _ link -> 'id link
val stored : 'id -> Household.id -> User.t list -> 'id link option
