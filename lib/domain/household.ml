module Lists = Proof.Lists

type id = Id of int

let id_to_int (Id id) = id

module Seats =
  Proof.Ints.Bounded
    (struct
      let min = 1
      let max = 12
    end)
    ()

type settings = {
  name : Text.t option;
  seats : Seats.t;
  address : Address.complete Address.t option;
}

type _ field = Name : Text.t option field | Seats : Seats.t field
type any = Any : _ field -> any

let all = [ Any Name; Any Seats ]

let get : type a. settings -> a field -> a =
 fun s -> function Name -> s.name | Seats -> s.seats

let default = { name = None; seats = Seats.min; address = None }

type t = {
  id : id;
  settings : settings;
  guests : Guest.id Guest.guest Lists.non_empty;
  invited : Event.id list;
}

let make id settings guests invited =
  Option.bind (Lists.of_list guests) (fun guests ->
      if Lists.length guests <= Seats.to_int settings.seats then
        Some
          {
            id;
            settings;
            guests;
            invited = List.sort_uniq Stdlib.compare invited;
          }
      else None)

let size h = Lists.length h.guests
let solo h = size h = 1
let full h = size h >= Seats.to_int h.settings.seats
let update h settings = make h.id settings (Lists.to_list h.guests) h.invited

let guest h id =
  List.find_opt (fun (g : _ Guest.guest) -> g.id = id) (Lists.to_list h.guests)

type joining = { household : id; guest : Guest.draft Guest.guest }

let join h guest = if full h then None else Some { household = h.id; guest }
