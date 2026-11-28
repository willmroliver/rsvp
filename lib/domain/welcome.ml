type step =
  | Greeting
  | Attending of User.id
  | Asking of User.id
  | About of User.id
  | Address
  | Review

let questioned forms responses user =
  List.exists
    (fun (r : Rsvp.response) ->
      r.user = user && r.status = Coming && Form.asked_at r.event forms <> [])
    responses

let steps (h : Household.t) forms responses =
  Greeting
  :: List.concat_map
       (fun (u : _ User.user) ->
         Attending u.id
         :: (if questioned forms responses u.id then [ Asking u.id ] else [])
         @ [ About u.id ])
       (Platform.Proof.Lists.to_list h.users)
  @ [ Address; Review ]

let expected (h : Household.t) forms responses =
  let replied user event =
    List.exists
      (fun (r : Rsvp.response) -> r.user = user && r.event = event)
      responses
  in
  steps h forms
    (responses
    @ List.concat_map
        (fun (u : _ User.user) ->
          List.filter_map
            (fun event ->
              if replied u.id event then None
              else
                Some ({ user = u.id; event; status = Coming } : Rsvp.response))
            h.invited)
        (Platform.Proof.Lists.to_list h.users))

let rec after step = function
  | s :: next :: _ when s = step -> Some next
  | _ :: rest -> after step rest
  | [] -> None

let before step steps = after step (List.rev steps)

let position step steps =
  let rec go n = function
    | [] -> None
    | s :: _ when s = step -> Some n
    | _ :: rest -> go (n + 1) rest
  in
  go 1 steps

type 'a move = Show of step | Send of 'a

let due (h : Household.t) responses = h.invited <> [] && responses = []
