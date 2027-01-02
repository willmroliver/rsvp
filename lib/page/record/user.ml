open Platform.Ui

include Spec.Make (struct
  type 'k t = Domain.User.profile
  type 'a field = 'a Domain.User.field
  type any = Domain.User.any = Any : _ field -> any

  let all = Domain.User.all
  let get = Domain.User.get

  include Wire.User.Model

  type lang = Lang.t

  let words (l : Lang.t) = l.words

  let label : type a. Lang.t -> a field -> string =
   fun l -> function
    | FirstName -> l.user.first_name
    | LastName -> l.user.last_name
    | Email -> l.user.email
    | Mobile -> l.user.mobile
    | Language -> l.user.language

  let widget : type a. Lang.t -> a field -> a Widget.t =
   fun l -> function
    | FirstName -> Input { kind = Text; placeholder = "" }
    | LastName -> Input { kind = Text; placeholder = "" }
    | Email -> Input { kind = Email; placeholder = l.user.email_example }
    | Mobile -> Input { kind = Tel; placeholder = l.user.mobile_example }
    | Language ->
        Segments
          (List.map
             (fun language -> (language, Language.name language))
             Language.all)

  let show : type a. Lang.t -> a field -> a -> string =
   fun _ -> function
    | FirstName -> Domain.Text.to_string
    | LastName -> Spec.optional Domain.Text.to_string
    | Email -> Spec.optional Domain.Contact.email_to_string
    | Mobile -> Spec.optional Domain.Contact.mobile_to_string
    | Language -> Language.name
end)
