open Common
open Domain.Guest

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
  | Email -> Spec.optional Domain.Contact.email_to_string
  | Mobile -> Spec.optional Domain.Contact.mobile_to_string

include Spec.Make (struct
  include Domain.Guest
  include Wire.Guest.Model

  type 'k t = 'k guest

  let label = label
  let widget = widget
  let show = show
end)
