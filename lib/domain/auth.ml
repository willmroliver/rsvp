module Lists = Proof.Lists
module Id = Proof.Ints.Id ()

type id = Id.t
type draft = unit

type 'id link = {
  id : 'id;
  household : Household.id;
  users : User.t Lists.non_empty;
}

let ids l = List.map User.id (Lists.to_list l.users)

let others ?except links =
  List.filter
    (fun l -> Option.fold ~none:true ~some:(fun e -> e.id <> l.id) except)
    links

let unlinked (h : Household.t) ?except links =
  let taken = List.concat_map ids (others ?except links) in
  List.filter
    (fun (u : User.t) -> not (List.mem u.id taken))
    (Lists.to_list h.users)

let scope h ?except links users =
  let free = unlinked h ?except links in
  let open Option.Syntax in
  let* found =
    List.fold_right
      (fun id found ->
        let* found = found in
        let+ u = List.find_opt (fun (u : User.t) -> u.id = id) free in
        u :: found)
      users (Some [])
  in
  Lists.of_list found

let make (h : Household.t) ~links users =
  Option.map
    (fun users -> { id = (); household = h.id; users })
    (scope h links users)

let rescope h ~links l users =
  Option.map (fun users -> { l with users }) (scope h ~except:l links users)

let user l id =
  List.find_opt (fun (u : User.t) -> u.id = id) (Lists.to_list l.users)

let language l =
  match
    List.sort_uniq compare
      (List.map
         (fun (u : User.t) -> u.profile.language)
         (Lists.to_list l.users))
  with
  | [ language ] -> Some language
  | _ -> None

type proof = Link | Email | Passkey of Passkey.id
type admission = Admitted | Moved_on

let admit proof (u : User.t) =
  match (proof, u.sign_in) with
  | Link, (Email | Passkey) -> Moved_on
  | Link, Link | (Email | Passkey _), _ -> Admitted

let with_id id l = { l with id }

let stored id household users =
  Option.map (fun users -> { id; household; users }) (Lists.of_list users)
