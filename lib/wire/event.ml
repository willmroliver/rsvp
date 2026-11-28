open Domain.Event
open Platform.Encoding
open Field
open Field.GADT

let id_codec = Platform.Encoding.Codec.map id_to_int (fun v -> Id v) int_codec

module Model =
  Make
    (struct
      include Domain.Event

      type 'k t = 'k event
    end)
    (struct
      let name : type a. a field -> string = function
        | Title -> "title"
        | Schedule -> "schedule"
        | Venue -> "venue"
        | Description -> "description"

      let wire : type a. a field -> a wire = function
        | Title -> One Domain.Text.codec
        | Schedule -> Many Calendar.span_codec
        | Venue -> One Domain.Text.codec
        | Description -> One Platform.Encoding.Codec.identity
    end)

let encode e = Model.encode e @ Address.Model.encode e.address

let parse fields =
  let open Decode in
  let+ title = Model.field fields Title
  and+ schedule = Model.field fields Schedule
  and+ venue = Model.field fields Venue
  and+ description = Model.field fields Description
  and+ address = Address.parse_complete fields in
  ({ id = (); title; schedule; venue; address; description } : draft event)

let decode = strict (Model.names @ Address.Model.names) parse
