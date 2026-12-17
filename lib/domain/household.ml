module Lists = Platform.Proof.Lists

type id = Id of int

let id_to_int (Id id) = id

type settings = {
  name : Text.t option;
  address : Address.complete Address.t option;
}

type _ field = Name : Text.t option field
type any = Any : _ field -> any

let all = [ Any Name ]
let get : type a. settings -> a field -> a = fun s -> function Name -> s.name
let default = { name = None; address = None }

type t = {
  id : id;
  settings : settings;
  users : User.id User.t Lists.non_empty;
}

let make id settings users =
  Option.map (fun users -> { id; settings; users }) (Lists.of_list users)

let update h settings = { h with settings }

let user h id =
  List.find_opt (fun (g : _ User.t) -> g.id = id) (Lists.to_list h.users)

type joining = { household : id; user : User.draft User.t }

let join h user = { household = h.id; user }

type removal = Emptied | Remains of t

let remove h id =
  Option.map
    (fun _ ->
      let rest =
        List.filter (fun (u : _ User.t) -> u.id <> id) (Lists.to_list h.users)
      in
      Option.fold ~none:Emptied
        ~some:(fun users -> Remains { h with users })
        (Lists.of_list rest))
    (user h id)

let within households id_of items =
  List.concat_map
    (fun h ->
      List.filter_map
        (fun x -> Option.map (fun _ -> (h, x)) (user h (id_of x)))
        items)
    households

let users households =
  List.concat_map (fun h -> Lists.to_list h.users) households
