open Platform.Ui
open Domain.User

let label : type a. a field -> string = function
  | FirstName -> "First name"
  | LastName -> "Last name"
  | Email -> "Email"
  | Mobile -> "Mobile"

let widget : type a. a field -> a Widget.t = function
  | FirstName -> Input { kind = Text; placeholder = "" }
  | LastName -> Input { kind = Text; placeholder = "" }
  | Email -> Input { kind = Email; placeholder = "name@example.com" }
  | Mobile -> Input { kind = Tel; placeholder = "+44 7700 900000" }

let show : type a. a field -> a -> string = function
  | FirstName -> Domain.Text.to_string
  | LastName -> Domain.Text.to_string
  | Email -> Platform.Ui.Spec.optional Domain.Contact.email_to_string
  | Mobile -> Platform.Ui.Spec.optional Domain.Contact.mobile_to_string

include Platform.Ui.Spec.Make (struct
  include Domain.User
  include Wire.User.Model

  type 'k t = 'k user

  let label = label
  let widget = widget
  let show = show
end)
