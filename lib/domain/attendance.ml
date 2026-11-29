module Lists = Platform.Proof.Lists

type attendee = {
  household : Household.t;
  user : User.id User.user;
  status : Rsvp.status option;
}

let invited households responses e =
  List.filter (fun (h : Household.t) -> List.mem e h.invited) households
  |> List.concat_map (fun (h : Household.t) ->
      List.map
        (fun (user : _ User.user) ->
          { household = h; user; status = Rsvp.status responses user.id e })
        (Lists.to_list h.users))

let everyone households =
  List.concat_map
    (fun (h : Household.t) ->
      List.map
        (fun user -> { household = h; user; status = None })
        (Lists.to_list h.users))
    households

let coming = List.filter (fun a -> a.status = Some Rsvp.Coming)

let asked households responses (owner : Form.owner) =
  match owner with
  | Profile -> everyone households
  | Event e -> coming (invited households responses e)

let find u = List.find_opt (fun a -> a.user.User.id = u)
let among users = List.filter (fun a -> List.mem a.user.User.id users)

let answers attendees =
  Answer.of_users (List.map (fun a -> a.user.User.id) attendees)

let tally attendees =
  List.map
    (fun status ->
      (status, List.length (List.filter (fun a -> a.status = status) attendees)))
    [ Some Rsvp.Coming; Some Rsvp.NotComing; None ]
