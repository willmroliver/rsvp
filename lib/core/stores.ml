open Port
open Domain

module type Households = sig
  type db

  val page :
    db:db -> Encoding.Listing.args -> Household.t Encoding.Listing.page io

  val list : db:db -> Household.t list io
  val get : db:db -> Household.id -> Household.t io
  val of_user : db:db -> User.id -> Household.t io
  val create : db:db -> User.draft User.t -> Household.id io
  val join : db:db -> Household.joining -> Event.id list -> User.id io
  val update : db:db -> Household.t -> unit io
  val delete : db:db -> Household.id -> unit io
end

module type Links = sig
  type db

  val get : db:db -> Auth.id -> Auth.id Auth.link io

  val of_email :
    db:db -> Contact.email -> (User.id User.t * Auth.id Auth.link) list io

  val of_user : db:db -> User.id -> (User.id User.t * Auth.id Auth.link) io
  val list : db:db -> Auth.id Auth.link list io
  val of_household : db:db -> Household.id -> Auth.id Auth.link list io
  val insert : db:db -> Auth.draft Auth.link -> Auth.id io
  val update : db:db -> Auth.id Auth.link -> unit io
  val delete : db:db -> Auth.id -> unit io
end

module type Users = sig
  type db

  val update : db:db -> User.id User.t -> unit io
  val update_sign_in : db:db -> User.id -> User.sign_in -> unit io
  val promote : db:db -> User.id -> unit io
  val demote : db:db -> User.id -> unit io
  val delete : db:db -> User.id -> unit io
end

module type Passkeys = sig
  type db

  val of_user : db:db -> User.id -> Passkey.id Passkey.t list io
  val get : db:db -> User.id -> Passkey.id -> Passkey.id Passkey.t io
  val insert : db:db -> Passkey.draft Passkey.t -> Passkey.id io
  val update : db:db -> Passkey.id Passkey.t -> unit io
  val delete : db:db -> User.id -> unit io
end

module type Codes = sig
  type db

  val of_users : db:db -> User.id list -> Code.id Code.t list io
  val insert : db:db -> Code.draft Code.t -> Code.id io
  val update : db:db -> Code.id Code.t -> unit io
  val delete : db:db -> User.id -> unit io
end

module type Events = sig
  type db

  val list : db:db -> Event.id Event.t list io
  val get : db:db -> Event.id -> Event.id Event.t io
  val insert : db:db -> Event.draft Event.t -> Event.id io
  val update : db:db -> Event.id Event.t -> unit io
  val delete : db:db -> Event.id -> unit io
end

module type Event_users = sig
  type db

  val list : db:db -> Event.user list io
  val of_users : db:db -> User.id list -> Event.user list io
  val of_event : db:db -> Event.id -> Event.user list io
  val replace : db:db -> User.id list -> Event.id list -> unit io
  val update : db:db -> Event.user list -> Form.Answer.t list -> unit io
end

module type Forms = sig
  type db

  val get : db:db -> Form.id -> Form.id Form.t io
  val list : db:db -> Form.id Form.t list io
  val profile : db:db -> Form.id Form.t list io
  val builtin : db:db -> string -> Form.id Form.t option io
  val insert : db:db -> Form.draft Form.t -> Form.id io
  val rename : db:db -> Form.id -> Text.t Localised.t -> unit io
  val delete : db:db -> Form.id -> unit io
end

module type Questions = sig
  type db

  val insert :
    db:db ->
    Form.id ->
    (Form.Question.draft, Form.Choice.draft) Form.Question.t ->
    Form.Question.id io

  val get :
    db:db ->
    Form.Question.id ->
    (Form.Question.id, Form.Choice.id) Form.Question.t io

  val form : db:db -> Form.Question.id -> Form.id io

  val builtin :
    db:db ->
    Form.id ->
    string ->
    (Form.Question.id, Form.Choice.id) Form.Question.t option io

  val reorder :
    db:db -> (Form.Question.id, Form.Choice.id) Form.Question.t list -> unit io

  val delete : db:db -> Form.Question.id -> unit io
end

module type Answers = sig
  type db

  val list :
    db:db ->
    (Form.Question.id, Form.Choice.id) Form.Question.t list ->
    Form.Answer.t list io

  val of_users :
    db:db ->
    (Form.Question.id, Form.Choice.id) Form.Question.t list ->
    User.id list ->
    Form.Answer.t list io

  val of_question :
    db:db ->
    (Form.Question.id, Form.Choice.id) Form.Question.t ->
    Form.Answer.t list io

  val revise :
    db:db ->
    (Form.Question.id, Form.Choice.id option) Form.Question.t ->
    dropping:Form.Answer.t list ->
    unit io

  val save : db:db -> User.id list -> Form.id -> Form.Answer.t list -> unit io
  val save_profile : db:db -> User.id -> Form.Answer.t list -> unit io
end

module type Texts = sig
  type db

  val list : db:db -> (Localised.id, Text.t) Localised.text list io
  val get : db:db -> Localised.id -> (Localised.id, Text.t) Localised.text io
  val use : db:db -> Localised.id -> Localised.use io
  val update : db:db -> (Localised.id, Text.t) Localised.text -> unit io
end

module type Mails = sig
  type db

  val list : db:db -> (Mail.id, Localised.id) Mail.t list io
  val get : db:db -> Mail.id -> (Mail.id, Localised.id) Mail.t io
  val insert : db:db -> (Mail.draft, unit) Mail.t -> Mail.id io
  val update : db:db -> (Mail.id, Localised.id option) Mail.t -> unit io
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
end

module type Photos = sig
  type db

  val list : db:db -> Photo.id Photo.t list io
  val get : db:db -> Photo.id -> Photo.id Photo.t io
  val of_digest : db:db -> Photo.digest -> Photo.id Photo.t option io
  val of_uploader : db:db -> User.id -> Photo.id Photo.t list io
  val outside : db:db -> Photo.Album.id -> Photo.id Photo.t list io
  val of_ids : db:db -> Photo.id list -> Photo.id Photo.t list io
  val insert : db:db -> Photo.draft Photo.t -> Photo.id io
  val update : db:db -> Photo.id Photo.t -> unit io
  val delete : db:db -> Photo.id -> unit io
end

module type Albums = sig
  type db

  val list : db:db -> Photo.Album.id Photo.Album.t list io
  val get : db:db -> Photo.Album.id -> Photo.Album.id Photo.Album.t io
  val insert : db:db -> Photo.Album.draft Photo.Album.t -> Photo.Album.id io
  val update : db:db -> Photo.Album.id Photo.Album.t -> unit io
  val delete : db:db -> Photo.Album.id -> unit io
end

module type Album_photos = sig
  type db

  val of_albums :
    db:db -> Photo.Album.id list -> (Photo.Album.id * Photo.id Photo.t) list io

  val of_photo : db:db -> Photo.id -> Photo.Album.id list io
  val insert : db:db -> Photo.Album.id -> Photo.id list -> unit io
  val replace : db:db -> Photo.id -> Photo.Album.id list -> unit io
end
