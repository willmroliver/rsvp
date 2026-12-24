open Platform.Ui
open Domain.Household

include Spec.Make (struct
  type 'k t = settings
  type 'a field = 'a Domain.Household.field
  type any = Domain.Household.any = Any : _ field -> any

  let all = all
  let get = get

  include Wire.Household.Model

  type lang = Lang.t

  let words (l : Lang.t) = l.words

  let label : type a. Lang.t -> a field -> string =
   fun l -> function Name -> l.household.name

  let widget : type a. Lang.t -> a field -> a Widget.t =
   fun l -> function
    | Name -> Input { kind = Text; placeholder = l.household.name_example }

  let show : type a. Lang.t -> a field -> a -> string =
   fun _ -> function Name -> Spec.optional Domain.Text.to_string
end)

let names users =
  let rec listed = function
    | [] -> ""
    | [ a ] -> a
    | [ a; b ] -> a ^ " & " ^ b
    | a :: rest -> a ^ ", " ^ listed rest
  in
  listed (List.map Domain.User.full_name (Proof.Lists.to_list users))

let title (h : t) =
  Option.fold ~none:(names h.users) ~some:Domain.Text.to_string h.settings.name
