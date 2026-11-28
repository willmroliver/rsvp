open Platform.Service
open Port
open Domain

module type Households = sig
  type db

  val page : db:db -> Listing.args -> Household.t Listing.page io
  val all : db:db -> Household.t list io
  val get : db:db -> Household.id -> Household.t io
  val of_user : db:db -> User.id -> Household.t io
  val create : db:db -> User.draft User.user -> Household.id io
  val join : db:db -> Household.joining -> User.id io
  val update : db:db -> Household.t -> unit io
  val delete : db:db -> Household.id -> unit io
end

module type Links = sig
  type db

  val get : db:db -> Auth.id -> Auth.id Auth.link io
  val of_household : db:db -> Household.id -> Auth.id Auth.link list io
  val insert : db:db -> Auth.draft Auth.link -> Auth.id io
  val update : db:db -> Auth.id Auth.link -> unit io
  val delete : db:db -> Auth.id -> unit io
end

module type Users = sig
  type db

  val update : db:db -> User.id User.user -> unit io
  val delete : db:db -> User.id -> unit io
end

module type Events = sig
  type db

  val all : db:db -> Event.id Event.event list io
  val get : db:db -> Event.id -> Event.id Event.event io
  val insert : db:db -> Event.draft Event.event -> Event.id io
  val update : db:db -> Event.id Event.event -> unit io
  val delete : db:db -> Event.id -> unit io
end

module type Invitations = sig
  type db

  val set : db:db -> Household.id -> Event.id list -> unit io
end

module type Forms = sig
  type db

  val get : db:db -> Form.id -> Form.id Form.form io
  val of_event : db:db -> Event.id -> Form.id Form.form list io
  val all : db:db -> Form.id Form.form list io
  val of_household : db:db -> Household.id -> Form.id Form.form list io
  val profile : db:db -> Form.id Form.form list io
  val builtin : db:db -> string -> Form.id Form.form option io
  val insert : db:db -> Form.draft Form.form -> Form.id io
  val rename : db:db -> Form.id -> Text.t -> unit io
  val delete : db:db -> Form.id -> unit io
end

module type Questions = sig
  type db

  val insert :
    db:db -> Form.id -> Question.draft Question.question -> Question.id io

  val get : db:db -> Question.id -> Question.id Question.question io
  val form : db:db -> Question.id -> Form.id io

  val builtin :
    db:db -> Form.id -> string -> Question.id Question.question option io

  val reorder : db:db -> Question.id Question.question list -> unit io
  val delete : db:db -> Question.id -> unit io
end

module type Responses = sig
  type db

  val all :
    db:db ->
    Question.id Question.question list ->
    (Domain.Rsvp.response list * Answer.t list) io

  val of_household :
    db:db ->
    Question.id Question.question list ->
    Household.id ->
    (Domain.Rsvp.response list * Answer.t list) io

  val of_question : db:db -> Question.id Question.question -> Answer.t list io

  val revise :
    db:db -> Question.id Question.question -> dropping:Answer.t list -> unit io

  val submit : db:db -> Domain.Rsvp.submission -> unit io
  val save_profile : db:db -> User.id -> Answer.t list -> unit io
end

let ( let* ) = Lwt_result.bind

module Profile_questions (F : Forms) (R : Responses with type db = F.db) =
struct
  let questions ~db = Lwt_result.map Form.questions (F.profile ~db)

  let answers ~db questions h =
    Lwt_result.map snd (R.of_household ~db questions h)
end
