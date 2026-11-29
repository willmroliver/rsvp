open Platform.Ui
open Domain.User

let label : type a. Lang.t -> a field -> string =
 fun l -> function
  | FirstName -> l.user.first_name
  | LastName -> l.user.last_name
  | Email -> l.user.email
  | Mobile -> l.user.mobile

let widget : type a. Lang.t -> a field -> a Widget.t =
 fun l -> function
  | FirstName -> Input { kind = Text; placeholder = "" }
  | LastName -> Input { kind = Text; placeholder = "" }
  | Email -> Input { kind = Email; placeholder = l.user.email_example }
  | Mobile -> Input { kind = Tel; placeholder = l.user.mobile_example }

let show : type a. Lang.t -> a field -> a -> string =
 fun _ -> function
  | FirstName -> Domain.Text.to_string
  | LastName -> Domain.Text.to_string
  | Email -> Platform.Ui.Spec.optional Domain.Contact.email_to_string
  | Mobile -> Platform.Ui.Spec.optional Domain.Contact.mobile_to_string

include Platform.Ui.Spec.Make (struct
  include Domain.User
  include Wire.User.Model

  type lang = Lang.t

  let words (l : Lang.t) = l.words
  let label = label
  let widget = widget
  let show = show
end)
