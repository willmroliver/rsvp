module Error = struct
  type t = Not_found | Conflict of string | Backend of string

  let to_string = function
    | Not_found -> "not found"
    | Conflict m -> "conflict: " ^ m
    | Backend m -> "backend: " ^ m
end

type 'a io = ('a, Error.t) result Lwt.t

module Listing = struct
  module Offset = Proof.Ints.Natural

  module Limit =
    Proof.Ints.Bounded
      (struct
        let min = 1
        let max = 100
      end)
      ()

  type args = { off : Offset.t; lim : Limit.t }
  type 'a page = { args : args; total : int; items : 'a list }

  let default = { off = Offset.min; lim = Option.get @@ Limit.of_int 25 }
end

module type Context = sig
  type db

  type t = {
    db : db;
    log : 'a. ('a, Format.formatter, unit, unit) format4 -> 'a;
  }
end
