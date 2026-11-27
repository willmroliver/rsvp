type status = Coming | NotComing

let statuses = [ Coming; NotComing ]

type 'user rsvp = {
  user_id : 'user;
  status : status;
  arriving_from : Text.t option;
  returning_to : Text.t option;
  transport : Requirement.transport;
  diet : Requirement.diet;
  allergens : Requirement.allergens;
  notes : Text.t option;
  plus_one : Text.t option;
}

type _ field =
  | Status : status field
  | ArrivingFrom : Text.t option field
  | ReturningTo : Text.t option field
  | Transport : Requirement.transport field
  | Diet : Requirement.diet field
  | Allergens : Requirement.allergens field
  | Notes : Text.t option field
  | PlusOne : Text.t option field

type any = Any : _ field -> any

let all =
  [
    Any Status;
    Any ArrivingFrom;
    Any ReturningTo;
    Any Transport;
    Any Diet;
    Any Allergens;
    Any Notes;
    Any PlusOne;
  ]

let get : type a. _ rsvp -> a field -> a =
 fun rsvp -> function
  | Status -> rsvp.status
  | ArrivingFrom -> rsvp.arriving_from
  | ReturningTo -> rsvp.returning_to
  | Transport -> rsvp.transport
  | Diet -> rsvp.diet
  | Allergens -> rsvp.allergens
  | Notes -> rsvp.notes
  | PlusOne -> rsvp.plus_one
