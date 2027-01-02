module Lists = Proof.Lists
module Id = Proof.Ints.Id ()

type id = Id.t
type settings = { name : Text.t option; address : Address.complete option }
type _ field = Name : Text.t option field
type any = Any : _ field -> any

let all = [ Any Name ]
let get : type a. settings -> a field -> a = fun s -> function Name -> s.name
let default = { name = None; address = None }

type t = { id : id; settings : settings; users : User.t Lists.non_empty }

let make id settings users =
  Option.map (fun users -> { id; settings; users }) (Lists.of_list users)

let update h settings = { h with settings }

let user h id =
  List.find_opt (fun (g : User.t) -> g.id = id) (Lists.to_list h.users)

type joining = { household : id; profile : User.profile }

let join h profile = { household = h.id; profile }

type removal = Emptied | Remains of t

let remove h id =
  Option.map
    (fun _ ->
      let rest =
        List.filter (fun (u : User.t) -> u.id <> id) (Lists.to_list h.users)
      in
      Option.fold ~none:Emptied
        ~some:(fun users -> Remains { h with users })
        (Lists.of_list rest))
    (user h id)

let pair households id_of items =
  List.concat_map
    (fun h ->
      List.filter_map
        (fun x -> Option.map (fun _ -> (h, x)) (user h (id_of x)))
        items)
    households

let members h ids =
  match
    List.partition
      (fun (g : User.t) -> List.mem g.id ids)
      (Lists.to_list h.users)
  with
  | [], _ -> None
  | _ :: _, [] -> Some User.everyone
  | g :: rest, _ :: _ -> Some (User.only (Lists.make g rest))

type selection = {
  tagged : Tag.id list;
  invited : Event_id.t list;
  uninvited : Event_id.t list;
}

let everyone = { tagged = []; invited = []; uninvited = [] }

let users households =
  List.concat_map (fun h -> Lists.to_list h.users) households
