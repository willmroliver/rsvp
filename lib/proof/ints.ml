module type Bounds = sig
  val min : int
  val max : int
end

module type S = sig
  type t = private int

  val min : t
  val max : t
  val of_int : int -> t option
  val clamp : int -> t
  val to_int : t -> int
end

module Bounded (B : Bounds) () = struct
  type t = int

  let min = B.min
  let max = B.max
  let of_int v = if B.min <= v && v <= B.max then Some v else None
  let clamp v = Int.max B.min (Int.min B.max v)
  let to_int v = v
end

module Natural =
  Bounded
    (struct
      let min = 0
      let max = max_int
    end)
    ()

module Positive =
  Bounded
    (struct
      let min = 1
      let max = max_int
    end)
    ()

module type Id = sig
  type t

  val of_int : int -> t
  val to_int : t -> int
end

module Id () = struct
  type t = int

  let of_int n = n
  let to_int n = n
end
