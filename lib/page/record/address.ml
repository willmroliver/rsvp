open Platform.Ui

let lines a =
  String.concat ", " (List.map Domain.Text.to_string (Domain.Address.lines a))

include Spec.Make (struct
  type 'k t = Domain.Address.partial
  type 'a field = 'a Domain.Address.field
  type any = Domain.Address.any = Any : _ field -> any

  let all = Domain.Address.all
  let get = Domain.Address.get

  include Wire.Address.Model

  type lang = Lang.t

  let words (l : Lang.t) = l.words

  let label : type a. Lang.t -> a field -> string =
   fun l -> function
    | Line1 -> l.address.line1
    | Line2 -> l.address.line2
    | City -> l.address.city
    | Country -> l.address.country
    | PostCode -> l.address.post_code

  let widget : type a. Lang.t -> a field -> a Widget.t =
   fun _ -> function
    | Line1 | Line2 | City | Country | PostCode ->
        Input { kind = Text; placeholder = "" }

  let show : type a. Lang.t -> a field -> a -> string =
   fun _ ->
    let line = Spec.optional Domain.Text.to_string in
    function
    | Line1 -> line
    | Line2 -> line
    | City -> line
    | Country -> line
    | PostCode -> line
end)

let summary (l : Lang.t) a =
  (l.address.line1, Option.fold ~none:l.address.not_given ~some:lines a)
