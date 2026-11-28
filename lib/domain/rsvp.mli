type status = Coming | NotComing

val statuses : status list

type response = { user : User.id; event : Event.id; status : status }

type submission = private {
  users : User.id list;
  responses : response list;
  answers : Answer.t list;
}

val of_users : User.id list -> response list -> response list

val submit :
  Household.t ->
  Form.id Form.form list ->
  response list ->
  Answer.t list ->
  submission option
