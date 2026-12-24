module Year : Proof.Ints.S

module Month : sig
  type t =
    | January
    | February
    | March
    | April
    | May
    | June
    | July
    | August
    | September
    | October
    | November
    | December

  val all : t list
  val to_int : t -> int
  val of_int : int -> t option
end

module Hour : Proof.Ints.S
module Minute : Proof.Ints.S

type day = private int
type date = private { year : Year.t; month : Month.t; day : day }
type time = private { hour : Hour.t; minute : Minute.t }
type datetime = private { date : date; time : time }

type error =
  | BadYear of int
  | BadMonth of int
  | BadDay of int
  | BadHour of int
  | BadMinute of int

val days_in_month : Year.t -> Month.t -> int
val make_date : year:int -> month:int -> day:int -> (date, error) result
val make_time : hour:int -> minute:int -> (time, error) result

val make_datetime :
  year:int ->
  month:int ->
  day:int ->
  hour:int ->
  minute:int ->
  (datetime, error) result

val at : date -> time -> datetime

type compare_result = LT | Eq | GT

val compare_result_of_int : int -> compare_result
val compare : datetime -> datetime -> compare_result

type span = private { from : datetime; until : datetime }

val make_span : datetime -> datetime -> span

type weekday =
  | Monday
  | Tuesday
  | Wednesday
  | Thursday
  | Friday
  | Saturday
  | Sunday

val weekday : date -> weekday
val days : date -> date -> int
