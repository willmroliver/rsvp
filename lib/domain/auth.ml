type id = Id of int
type draft = unit

let id_to_int (Id id) = id

type 'id link = { id : 'id; household : Household.id; users : User.id list }

let others ?except links =
  List.filter
    (fun l -> Option.fold ~none:true ~some:(fun e -> e.id <> l.id) except)
    links

let unlinked (h : Household.t) ?except links =
  let taken = List.concat_map (fun l -> l.users) (others ?except links) in
  List.filter
    (fun (u : _ User.user) -> not (List.mem u.id taken))
    (Platform.Proof.Lists.to_list h.users)

let scope h ?except links users =
  let free =
    List.map (fun (u : _ User.user) -> u.id) (unlinked h ?except links)
  in
  match List.sort_uniq compare users with
  | [] -> None
  | users when List.for_all (fun u -> List.mem u free) users -> Some users
  | _ -> None

let make (h : Household.t) ~links users =
  Option.map
    (fun users -> { id = (); household = h.id; users })
    (scope h links users)

let rescope (h : Household.t) ~links l users =
  if l.household <> h.id then None
  else
    Option.map (fun users -> { l with users }) (scope h ~except:l links users)

let with_id id l = { l with id }
let stored id household users = { id; household; users }

let admin h l =
  l.users <> []
  && List.for_all
       (fun u ->
         Option.fold ~none:false
           ~some:(fun (u : _ User.user) -> u.admin)
           (Household.user h u))
       l.users

let household h l = Household.only h l.users
