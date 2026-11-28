type status = Coming | NotComing

let statuses = [ Coming; NotComing ]

type response = { guest : Guest.id; event : Event.id; status : status }

type submission = {
  household : Household.id;
  responses : response list;
  answers : Answer.t list;
}

let submit (h : Household.t) responses answers =
  let guests =
    List.map (fun (g : _ Guest.guest) -> g.id) (Proof.Lists.to_list h.guests)
  in
  let expected =
    List.concat_map (fun g -> List.map (fun e -> (g, e)) h.invited) guests
  in
  let given = List.map (fun r -> (r.guest, r.event)) responses in
  if
    h.invited <> []
    && List.sort compare given = List.sort compare expected
    && List.for_all (fun a -> List.mem (Answer.guest a) guests) answers
  then Some { household = h.id; responses; answers }
  else None
