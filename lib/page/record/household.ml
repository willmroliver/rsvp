open Platform.Ui
module H = Domain.Household
open H

let label : type a. a field -> string = function
  | Name -> "Household name"
  | Seats -> "Seats"

let widget : type a. a field -> a Widget.t = function
  | Name -> Input { kind = Text; placeholder = "e.g. The Lovelaces" }
  | Seats -> Input { kind = Number; placeholder = "" }

let show : type a. a field -> a -> string = function
  | Name -> Platform.Ui.Spec.optional Domain.Text.to_string
  | Seats -> fun s -> string_of_int (Seats.to_int s)

include Platform.Ui.Spec.Make (struct
  type 'k t = settings
  type 'a field = 'a H.field
  type any = H.any = Any : _ field -> any

  let all = all
  let get = get

  include Wire.Household.Model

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

let seats (h : t) =
  Printf.sprintf "%d of %d" (size h) (Seats.to_int h.settings.seats)
