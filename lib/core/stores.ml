open Port
open Domain

module type Households = sig
  type db

  val page :
    db:db ->
    Household.selection ->
    Encoding.Listing.args ->
    Household.t Encoding.Listing.page io

  val list : db:db -> Household.t list io
  val of_ids : db:db -> Household.id list -> Household.t list io
  val of_users : db:db -> User.id list -> Household.t list io
  val get : db:db -> Household.id -> Household.t io
  val of_user : db:db -> User.id -> Household.t io
  val create : db:db -> User.profile -> Household.id io
  val join : db:db -> Household.joining -> Event.id list -> User.id io
  val update : db:db -> Household.t -> unit io
  val delete : db:db -> Household.id -> unit io
end

module type Links = sig
  type db

  val get : db:db -> Auth.id -> Auth.(id link) io
  val of_email : db:db -> Contact.email -> (User.t * Auth.(id link)) list io
  val of_user : db:db -> User.id -> (User.t * Auth.(id link)) io

  val of_users :
    db:db -> User.id list -> (User.t * Auth.(id link) option) list io

  val unlinked : db:db -> User.id list io
  val of_household : db:db -> Household.id -> Auth.(id link) list io
  val insert : db:db -> Auth.(draft link) -> Auth.id io
  val update : db:db -> Auth.(id link) -> unit io
  val delete : db:db -> Auth.id -> unit io
end

module type Users = sig
  type db

  val admins : db:db -> User.t list io
  val update : db:db -> User.id -> User.profile -> unit io
  val update_sign_in : db:db -> User.id -> User.sign_in -> unit io
  val promote : db:db -> User.id -> unit io
  val demote : db:db -> User.id -> unit io
  val delete : db:db -> User.id -> unit io
end

module type Passkeys = sig
  type db

  val of_user : db:db -> User.id -> Passkey.(id t) list io
  val get : db:db -> User.id -> Passkey.id -> Passkey.(id t) io
  val insert : db:db -> Passkey.(draft t) -> Passkey.id io
  val update : db:db -> Passkey.(id t) -> unit io
  val delete : db:db -> User.id -> unit io
end

module type Codes = sig
  type db

  val live : db:db -> now:int -> User.id list -> Code.(id t) list io
  val recent : db:db -> now:int -> User.id -> Code.(id t) list io
  val insert : db:db -> Code.(draft t) -> Code.id io
  val update : db:db -> Code.(id t) -> unit io
  val delete : db:db -> User.id -> unit io
end

module type Events = sig
  type db

  val list : db:db -> Event.(id t) list io
  val of_ids : db:db -> Event.id list -> Event.(id t) list io
  val get : db:db -> Event.id -> Event.(id t) io
  val insert : db:db -> Event.(draft t) -> Event.id io
  val update : db:db -> Event.(id t) -> unit io
  val delete : db:db -> Event.id -> unit io
end

module type Event_users = sig
  type db

  val list : db:db -> Event.user list io
  val of_users : db:db -> User.id list -> Event.user list io
  val of_event : db:db -> Event.id -> Event.user list io
  val insert : db:db -> User.id list -> Event.id -> unit io
  val delete : db:db -> User.id list -> Event.id -> unit io
  val update : db:db -> Event.user list -> Form.Answer.t list -> unit io
end

module type Tags = sig
  type db

  val list : db:db -> Tag.(id t) list io
  val insert : db:db -> Tag.(draft t) -> Tag.id io
  val update : db:db -> Tag.(id t) -> unit io
  val delete : db:db -> Tag.id -> unit io
end

module type User_tags = sig
  type db

  val of_users :
    db:db ->
    User.id list ->
    (Tag.(id t) * User.id Proof.Lists.non_empty) list io

  val replace : db:db -> (User.id * Tag.id list) list -> unit io
  val insert : db:db -> User.id list -> Tag.id -> unit io
  val delete : db:db -> User.id list -> Tag.id -> unit io
end

module type Photo_users = sig
  type db

  val page :
    db:db ->
    Photo.id ->
    Text.t option ->
    Encoding.Listing.args ->
    Photo.user Encoding.Listing.page io

  val insert : db:db -> Photo.id -> User.id list -> unit io
  val delete : db:db -> Photo.id -> User.id list -> unit io
end

module type Forms = sig
  type db

  val get : db:db -> Form.id -> Form.(id t) io
  val list : db:db -> Form.(id t) list io
  val of_ids : db:db -> Form.id list -> Form.(id t) list io
  val asking : db:db -> User.id -> Form.id list io
  val with_photos : db:db -> Form.(id t) list io
  val profile : db:db -> Form.(id t) list io
  val builtin : db:db -> string -> Form.(id t) option io
  val insert : db:db -> Form.(draft t) -> Form.id io
  val rename : db:db -> Form.id -> Text.t Localised.t -> unit io
  val delete : db:db -> Form.id -> unit io
end

module type Questions = sig
  type db

  val insert :
    db:db ->
    Form.id ->
    Form.((Question.draft, Choice.draft) Question.t) ->
    Form.Question.id io

  val get :
    db:db -> Form.Question.id -> Form.((Question.id, Choice.id) Question.t) io

  val form : db:db -> Form.Question.id -> Form.id io

  val builtin :
    db:db ->
    Form.id ->
    string ->
    Form.((Question.id, Choice.id) Question.t) option io

  val reorder :
    db:db -> Form.((Question.id, Choice.id) Question.t) list -> unit io

  val delete : db:db -> Form.Question.id -> unit io
end

module type Answers = sig
  type db

  val list :
    db:db ->
    Form.((Question.id, Choice.id) Question.t) list ->
    Form.Answer.t list io

  val of_users :
    db:db ->
    Form.((Question.id, Choice.id) Question.t) list ->
    User.id list ->
    Form.Answer.t list io

  val of_question :
    db:db -> Form.((Question.id, Choice.id) Question.t) -> Form.Answer.t list io

  val revise :
    db:db ->
    Form.((Question.id, Choice.id option) Question.t) ->
    dropping:Form.Answer.t list ->
    unit io

  val save : db:db -> User.id list -> Form.id -> Form.Answer.t list -> unit io
  val save_profile : db:db -> User.id -> Form.Answer.t list -> unit io
end

module type Texts = sig
  type db

  val of_status :
    db:db -> Localised.status -> Localised.((id, Text.t) text) list io

  val page :
    db:db ->
    Localised.status ->
    Encoding.Listing.args ->
    Localised.((id, Text.t) text) Encoding.Listing.page io

  val get : db:db -> Localised.id -> Localised.((id, Text.t) text) io
  val use : db:db -> Localised.id -> Localised.use io
  val update : db:db -> Localised.((id, Text.t) text) -> unit io
end

module type Mails = sig
  type db

  val list : db:db -> Mail.((id, Localised.id) t) list io
  val get : db:db -> Mail.id -> Mail.((id, Localised.id) t) io
  val insert : db:db -> Mail.((draft, unit) t) -> Mail.id io
  val update : db:db -> Mail.((id, Localised.id option) t) -> unit io
  val delete : db:db -> Mail.id -> unit io
end

module type Hooks = sig
  type db

  val list : db:db -> (Mail.hook * Mail.id) list io
  val get : db:db -> Mail.hook -> Mail.id io
  val insert : db:db -> Mail.hook -> Mail.id -> unit io
  val update : db:db -> Mail.hook -> Mail.id -> unit io
end

module type Mail_users = sig
  type db

  val insert : db:db -> Mail.id -> User.id -> unit io
  val of_mail : db:db -> Mail.id -> User.id list io
  val unsent : db:db -> Mail.id -> Mail.audience -> User.id list io
end

module type Photos = sig
  type db

  val get : db:db -> Photo.id -> Photo.(id t) io
  val of_digest : db:db -> Photo.digest -> Photo.(id t) option io

  val within :
    db:db ->
    ( User.t,
      Household.t,
      Event.(id t),
      Photo.Album.(id t),
      Form.(id t) )
    Photo.within ->
    Photo.(id t) list io

  val page :
    db:db ->
    ( User.t,
      Household.t,
      Event.(id t),
      Photo.Album.(id t),
      Form.(id t) )
    Photo.within ->
    Encoding.Listing.args ->
    Photo.(id t) Encoding.Listing.page io

  val around :
    db:db ->
    ( User.t,
      Household.t,
      Event.(id t),
      Photo.Album.(id t),
      Form.(id t) )
    Photo.within ->
    Photo.id ->
    (Photo.(id t) option * Photo.(id t) option) option io

  val unfiled : db:db -> Photo.(id t) list io
  val unfiled_of_ids : db:db -> Photo.id list -> Photo.(id t) list io

  val uploads :
    db:db -> (Household.t * (User.t * int) Proof.Lists.non_empty) list io

  val outside :
    db:db ->
    Photo.Album.id ->
    Encoding.Listing.args ->
    Photo.(id t) Encoding.Listing.page io

  val of_ids : db:db -> Photo.id list -> Photo.(id t) list io
  val insert : db:db -> Photo.(draft t) -> Photo.id io
  val update : db:db -> Photo.(id t) -> unit io
  val delete : db:db -> Photo.id -> unit io
end

module type Albums = sig
  type db

  val list : db:db -> Photo.Album.(id t) list io
  val of_ids : db:db -> Photo.Album.id list -> Photo.Album.(id t) list io

  val of_person :
    db:db ->
    ?photo:Photo.id ->
    Photo.Album.key list ->
    Photo.Album.(id t) list io

  val get : db:db -> Photo.Album.id -> Photo.Album.(id t) io
  val insert : db:db -> Photo.Album.(draft t) -> Photo.Album.id io
  val update : db:db -> Photo.Album.(id t) -> unit io
  val delete : db:db -> Photo.Album.id -> unit io
end

module type Album_photos = sig
  type db

  val of_albums :
    db:db ->
    Photo.Album.(id t) list ->
    (Photo.Album.(id t) * Photo.(id t) list) list io

  val page :
    db:db ->
    Photo.Album.(id t) list ->
    Encoding.Listing.args ->
    (Photo.Album.(id t) * Photo.(id t) Encoding.Listing.page) list io

  val of_photo : db:db -> Photo.id -> Photo.Album.id list io
  val insert : db:db -> Photo.Album.id -> Photo.id list -> unit io
  val replace : db:db -> Photo.id -> Photo.Album.id list -> unit io
end
