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

module Bounded (_ : Bounds) () : S
module Natural : S
module Positive : S

module type Id = sig
  type t

  val of_int : int -> t
  val to_int : t -> int
end

module Id () : Id
