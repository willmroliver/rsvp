open Domain.Rsvp
open Common
open Basic
open Basic.GADT

let status_codec =
  Tool.Codec.enum ~all:statuses (function
    | Coming -> "coming"
    | NotComing -> "not_coming")

module Model =
  Make
    (struct
      include Domain.Rsvp

      type 'k t = 'k rsvp
    end)
    (struct
      let name : type a. a field -> string = function
        | Status -> "status"
        | ArrivingFrom -> "arriving_from"
        | ReturningTo -> "returning_to"
        | Transport -> "transport"
        | Diet -> "diet"
        | Allergens -> "allergens"
        | Notes -> "notes"
        | PlusOne -> "plus_one"

      let wire : type a. a field -> a wire = function
        | Status -> One status_codec
        | ArrivingFrom -> One (optional text_codec)
        | ReturningTo -> One (optional text_codec)
        | Transport -> One Requirement.transport_codec
        | Diet -> One Requirement.diet_codec
        | Allergens -> Many Requirement.allergens_codec
        | Notes -> One (optional text_codec)
        | PlusOne -> One (optional text_codec)
    end)

let decode fields =
  let open Decode in
  let+ () = Model.known fields
  and+ status = Model.field fields Status
  and+ arriving_from = Model.field fields ArrivingFrom
  and+ returning_to = Model.field fields ReturningTo
  and+ transport = Model.field fields Transport
  and+ diet = Model.field fields Diet
  and+ allergens = Model.field fields Allergens
  and+ notes = Model.field fields Notes
  and+ plus_one = Model.field fields PlusOne in
  ({
     user_id = ();
     status;
     arriving_from;
     returning_to;
     transport;
     diet;
     allergens;
     notes;
     plus_one;
   }
    : unit rsvp)
