module Lists = Platform.Proof.Lists

type id = Id of int
type draft = unit

let id_to_int (Id id) = id

type 'id link = {
  id : 'id;
  household : Household.id;
  users : User.id User.t Lists.non_empty;
}

let ids l = List.map (fun (u : _ User.t) -> u.id) (Lists.to_list l.users)

let others ?except links =
  List.filter
    (fun l -> Option.fold ~none:true ~some:(fun e -> e.id <> l.id) except)
    links

let unlinked (h : Household.t) ?except links =
  let taken = List.concat_map ids (others ?except links) in
  List.filter
    (fun (u : _ User.t) -> not (List.mem u.id taken))
    (Lists.to_list h.users)

let scope h ?except links users =
  let free = unlinked h ?except links in
  List.fold_right
    (fun id found ->
      Option.bind found (fun found ->
          Option.map
            (fun u -> u :: found)
            (List.find_opt (fun (u : _ User.t) -> u.id = id) free)))
    users (Some [])
  |> Fun.flip Option.bind Lists.of_list

let make (h : Household.t) ~links users =
  Option.map
    (fun users -> { id = (); household = h.id; users })
    (scope h links users)

let rescope h ~links l users =
  Option.map (fun users -> { l with users }) (scope h ~except:l links users)

let user l id =
  List.find_opt (fun (u : _ User.t) -> u.id = id) (Lists.to_list l.users)

let language l =
  match
    List.sort_uniq compare
      (List.map (fun (u : _ User.t) -> u.language) (Lists.to_list l.users))
  with
  | [ language ] -> Some language
  | _ -> None

type proof = Link | Email | Passkey of Passkey.id

let admit proof (u : _ User.t) =
  match (proof, u.sign_in) with
  | Link, (Email | Passkey) -> None
  | Link, Link | (Email | Passkey _), _ -> Some u

let with_id id l = { l with id }

let stored id household users =
  Option.map (fun users -> { id; household; users }) (Lists.of_list users)
