open Domain.Event
open Common
open Basic
open Basic.GADT

let id_codec = Tool.Codec.map id_to_int (fun v -> Id v) int_codec

module Model =
  Make
    (struct
      include Domain.Event

      type 'k t = 'k event
    end)
    (struct
      let name : type a. a field -> string = function
        | VenueID -> "venue_id"
        | Times -> "times"
        | Title -> "title"
        | Body -> "body"

      let wire : type a. a field -> a wire = function
        | VenueID -> One Location.id_codec
        | Times -> Many Calendar.span_codec
        | Title -> One text_codec
        | Body -> One Tool.Codec.identity
    end)

let decode fields =
  let open Decode in
  let+ () = Model.known fields
  and+ venue_id = Model.field fields VenueID
  and+ times = Model.field fields Times
  and+ title = Model.field fields Title
  and+ body = Model.field fields Body in
  ({ id = (); venue_id; times; title; body } : draft event)
