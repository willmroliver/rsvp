open Platform.Ui
module H = Domain.Household
open H

let label : type a. Lang.t -> a field -> string =
 fun l -> function Name -> l.household.name | Seats -> l.household.seats

let widget : type a. Lang.t -> a field -> a Widget.t =
 fun l -> function
  | Name -> Input { kind = Text; placeholder = l.household.name_example }
  | Seats -> Input { kind = Number; placeholder = "" }

let show : type a. Lang.t -> a field -> a -> string =
 fun _ -> function
  | Name -> Platform.Ui.Spec.optional Domain.Text.to_string
  | Seats -> fun s -> string_of_int (Seats.to_int s)

include Platform.Ui.Spec.Make (struct
  type 'k t = settings
  type 'a field = 'a H.field
  type any = H.any = Any : _ field -> any

  let all = all
  let get = get

  include Wire.Household.Model

  type lang = Lang.t

  let words (l : Lang.t) = l.words
  let label = label
  let widget = widget
  let show = show
end)

let names users =
  let rec listed = function
    | [] -> ""
    | [ a ] -> a
    | [ a; b ] -> a ^ " & " ^ b
    | a :: rest -> a ^ ", " ^ listed rest
  in
  listed (List.map Domain.User.full_name (Platform.Proof.Lists.to_list users))

let title (h : t) =
  Option.fold ~none:(names h.users) ~some:Domain.Text.to_string h.settings.name

let seats (l : Lang.t) (h : t) =
  l.household.seats_taken ~taken:(size h) ~seats:(Seats.to_int h.settings.seats)
