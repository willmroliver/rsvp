type status = Coming | NotComing

val statuses : status list

type response = { guest : Guest.id; event : Event.id; status : status }

type submission = private {
  household : Household.id;
  responses : response list;
  answers : Answer.t list;
}

val submit : Household.t -> response list -> Answer.t list -> submission option
