open Common
open Domain

module type UserRepo = sig
  type db

  val insert : db:db -> User.draft User.user -> User.id io
  val get : db:db -> User.id -> User.id User.user io
  val list : db:db -> Listing.args -> User.id User.user Listing.page io
  val update : db:db -> User.id User.user -> unit io
  val delete : db:db -> User.id -> unit io
end

module Users (Context : Context) (Repo : UserRepo with type db = Context.db) =
struct
  open Context

  let create ctx user = Repo.insert ~db:ctx.db user
  let get ctx id = Repo.get ~db:ctx.db id
  let list ctx args = Repo.list ~db:ctx.db args

  let update ctx id (user : User.draft User.user) =
    Repo.update ~db:ctx.db { user with id }

  let delete ctx id = Repo.delete ~db:ctx.db id
end

module type RsvpRepo = sig
  type db

  val list :
    db:db -> Listing.args -> (string * User.id Rsvp.rsvp) Listing.page io
end

module Rsvps (Context : Context) (Repo : RsvpRepo with type db = Context.db) =
struct
  open Context

  let list ctx args = Repo.list ~db:ctx.db args
end
