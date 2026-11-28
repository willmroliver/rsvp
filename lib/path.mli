include module type of struct
  include Platform.Http.Route
end

val home : unit route
val rsvp : unit route
val welcome : unit route
val profile : unit route
val profile_address : unit route
val profile_user : Domain.User.id route
val theme : unit route
val auth : string route
val stylesheet : string route
val admin_households : unit route
val admin_household_new : unit route
val admin_household : Domain.Household.id route
val admin_household_delete : Domain.Household.id route
val admin_household_users : Domain.Household.id route
val admin_household_invitations : Domain.Household.id route
val admin_household_links : Domain.Household.id route
val admin_link : Domain.Auth.id route
val admin_link_delete : Domain.Auth.id route
val admin_user : Domain.User.id route
val admin_user_delete : Domain.User.id route
val admin_events : unit route
val admin_event_new : unit route
val admin_event : Domain.Event.id route
val admin_event_delete : Domain.Event.id route
val admin_event_forms : Domain.Event.id route
val admin_forms : unit route
val admin_form : Domain.Form.id route
val admin_form_delete : Domain.Form.id route
val admin_form_questions : Domain.Form.id route
val admin_question : Domain.Question.id route
val admin_question_delete : Domain.Question.id route
val admin_question_move : Domain.Question.id route
val admin_responses : unit route
val admin_answers : unit route
