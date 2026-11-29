type status = Coming | NotComing

let statuses = [ Coming; NotComing ]

type response = { user : User.id; event : Event.id; status : status }

type submission = {
  users : User.id list;
  responses : response list;
  answers : Answer.t list;
}

let of_users users responses =
  List.filter (fun r -> List.mem r.user users) responses

let status responses user event =
  List.find_map
    (fun r -> if r.user = user && r.event = event then Some r.status else None)
    responses

let replied responses user = List.exists (fun r -> r.user = user) responses

let asked forms responses user =
  List.concat_map
    (fun r ->
      if r.user = user && r.status = Coming then Form.asked_at r.event forms
      else [])
    responses
  |> List.map Question.id

let submit (h : Household.t) forms responses answers =
  let users =
    List.map
      (fun (u : _ User.user) -> u.id)
      (Platform.Proof.Lists.to_list h.users)
  in
  let expected =
    List.concat_map (fun u -> List.map (fun e -> (u, e)) h.invited) users
  in
  let given = List.map (fun r -> (r.user, r.event)) responses in
  if
    h.invited <> []
    && List.sort compare given = List.sort compare expected
    && List.for_all
         (fun a ->
           List.mem (Answer.question a) (asked forms responses (Answer.user a)))
         answers
  then Some { users; responses; answers }
  else None
