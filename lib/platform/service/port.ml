type 'a io = ('a, Error.t) result Lwt.t

module type Context = sig
  type db

  type t = {
    db : db;
    log : 'a. ('a, Format.formatter, unit, unit) format4 -> 'a;
  }
end
