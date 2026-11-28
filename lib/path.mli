type t = private string

val to_string : t -> string
val with_query : (string * string) list -> t -> t

type 'a route

val pattern : _ route -> string
val sub : 'a route -> string -> 'a route
val link : 'a route -> 'a -> t
val parse : 'a route -> (string -> string) -> 'a option
val of_target : string -> t
val local : string -> t option
val within : t -> t -> bool
val with_fragment : string -> t -> t
val home : unit route
val rsvp : unit route
val profile : unit route
val profile_address : unit route
val profile_guest : Domain.Guest.id route
val theme : unit route
val stylesheet : string route
val admin_households : unit route
val admin_household_new : unit route
val admin_household : Domain.Household.id route
val admin_household_delete : Domain.Household.id route
val admin_household_guests : Domain.Household.id route
val admin_household_invitations : Domain.Household.id route
val admin_guest : Domain.Guest.id route
val admin_guest_delete : Domain.Guest.id route
val admin_events : unit route
val admin_event_new : unit route
val admin_event : Domain.Event.id route
val admin_forms : unit route
val admin_form : Domain.Form.id route
val admin_form_delete : Domain.Form.id route
val admin_form_questions : Domain.Form.id route
val admin_question : Domain.Question.id route
val admin_question_delete : Domain.Question.id route
val admin_question_move : Domain.Question.id route
val admin_responses : unit route
val admin_answers : unit route
