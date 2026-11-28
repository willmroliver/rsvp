module Lists = Platform.Proof.Lists

type attendee = {
  household : Household.t;
  user : User.id User.user;
  status : Rsvp.status option;
}

let status responses (u : _ User.user) e =
  List.find_map
    (fun (r : Rsvp.response) ->
      if r.user = u.id && r.event = e then Some r.status else None)
    responses

let invited households responses e =
  List.filter (fun (h : Household.t) -> List.mem e h.invited) households
  |> List.concat_map (fun (h : Household.t) ->
      List.map
        (fun user -> { household = h; user; status = status responses user e })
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

let answers attendees =
  Answer.of_users (List.map (fun a -> a.user.User.id) attendees)

let tally attendees =
  List.map
    (fun status ->
      (status, List.length (List.filter (fun a -> a.status = status) attendees)))
    [ Some Rsvp.Coming; Some Rsvp.NotComing; None ]
