type 'a io = ('a, Error.t) result Lwt.t

module type Context = sig
  type db
  type t = { db : db }
end
