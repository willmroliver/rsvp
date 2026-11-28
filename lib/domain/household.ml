module Lists = Platform.Proof.Lists

type id = Id of int

let id_to_int (Id id) = id

module Seats =
  Platform.Proof.Ints.Bounded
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
  users : User.id User.user Lists.non_empty;
  invited : Event.id list;
}

let make id settings users invited =
  Option.bind (Lists.of_list users) (fun users ->
      if Lists.length users <= Seats.to_int settings.seats then
        Some
          {
            id;
            settings;
            users;
            invited = List.sort_uniq Stdlib.compare invited;
          }
      else None)

let size h = Lists.length h.users
let solo h = size h = 1
let full h = size h >= Seats.to_int h.settings.seats

let only h ids =
  Option.map
    (fun users -> { h with users })
    (Lists.of_list
       (List.filter
          (fun (u : _ User.user) -> List.mem u.id ids)
          (Lists.to_list h.users)))

let update h settings = make h.id settings (Lists.to_list h.users) h.invited

let user h id =
  List.find_opt (fun (g : _ User.user) -> g.id = id) (Lists.to_list h.users)

type joining = { household : id; user : User.draft User.user }

let join h user = if full h then None else Some { household = h.id; user }

type removal = Emptied | Remains of t

let remove h id =
  Option.map
    (fun _ ->
      let rest =
        List.filter
          (fun (u : _ User.user) -> u.id <> id)
          (Lists.to_list h.users)
      in
      Option.fold ~none:Emptied
        ~some:(fun users -> Remains { h with users })
        (Lists.of_list rest))
    (user h id)

let invited_events h (events : Event.id Event.event list) =
  List.filter (fun (e : _ Event.event) -> List.mem e.id h.invited) events

let find households id = List.find_map (fun h -> user h id) households
