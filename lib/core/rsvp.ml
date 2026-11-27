open Common
open Domain

module type RsvpRepo = sig
  type db

  val upsert : db:db -> User.id Rsvp.rsvp -> unit io
  val get : db:db -> User.id -> User.id Rsvp.rsvp io
end

module Make (Context : Context) (Repo : RsvpRepo with type db = Context.db) =
struct
  open Context

  let submit ctx user (rsvp : unit Rsvp.rsvp) =
    Repo.upsert ~db:ctx.db { rsvp with user_id = user }

  let find ctx user =
    Repo.get ~db:ctx.db user
    |> Lwt.map (function
      | Ok rsvp -> Ok (Some rsvp)
      | Error Error.Not_found -> Ok None
      | Error e -> Error e)
end
