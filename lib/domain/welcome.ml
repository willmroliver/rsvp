type user = User.id User.user

type t =
  | Attending of { user : user; events : Event.id list }
  | Event_forms of { user : user; replies : Rsvp.response list }
  | Profile of {
      user : user;
      replies : Rsvp.response list;
      answers : Answer.t list;
    }
  | Address of {
      user : user;
      replies : Rsvp.response list;
      answers : Answer.t list;
      profile : Answer.t list;
    }
  | Confirm of {
      user : user;
      replies : Rsvp.response list;
      answers : Answer.t list;
      profile : Answer.t list;
      address : Address.complete Address.t option;
    }

let user = function
  | Attending { user; _ }
  | Event_forms { user; _ }
  | Profile { user; _ }
  | Address { user; _ }
  | Confirm { user; _ } ->
      user

let start (user : user) events replies =
  if events = [] || Rsvp.replied replies user.id then None
  else Some (Attending { user; events })

let asked forms (user : user) replies =
  List.filter
    (fun (f : _ Form.form) ->
      match f.owner with
      | Event e ->
          f.questions <> [] && Rsvp.status replies user.id e = Some Coming
      | Profile -> false)
    forms

let own (user : user) answers =
  List.for_all (fun a -> Answer.user a = user.id) answers

let attend forms t replies =
  match t with
  | Attending { user; events }
    when List.sort compare
           (List.map (fun (r : Rsvp.response) -> r.event) replies)
         = List.sort compare events
         && List.for_all (fun (r : Rsvp.response) -> r.user = user.id) replies
    ->
      Some
        (if asked forms user replies = [] then
           Profile { user; replies; answers = [] }
         else Event_forms { user; replies })
  | _ -> None

let answer forms t answers =
  match t with
  | Event_forms { user; replies }
    when own user answers
         && List.for_all
              (fun a ->
                List.mem (Answer.question a)
                  (List.map Question.id
                     (Form.questions (asked forms user replies))))
              answers ->
      Some (Profile { user; replies; answers })
  | _ -> None

let profile t profile =
  match t with
  | Profile { user; replies; answers } when own user profile ->
      Some (Address { user; replies; answers; profile })
  | _ -> None

let address t address =
  match t with
  | Address { user; replies; answers; profile } ->
      Some (Confirm { user; replies; answers; profile; address })
  | _ -> None

let back forms = function
  | Attending _ -> None
  | Profile { user; replies; _ } when asked forms user replies <> [] ->
      Some (Event_forms { user; replies })
  | Event_forms { user; replies } | Profile { user; replies; _ } ->
      Some
        (Attending
           {
             user;
             events = List.map (fun (r : Rsvp.response) -> r.event) replies;
           })
  | Address { user; replies; answers; _ } ->
      Some (Profile { user; replies; answers })
  | Confirm { user; replies; answers; profile; _ } ->
      Some (Address { user; replies; answers; profile })

let rec earlier forms t =
  Option.fold ~none:[] ~some:(fun p -> earlier forms p @ [ p ]) (back forms t)

let progress forms t =
  let questioned =
    match t with
    | Attending { events; _ } ->
        List.exists (fun e -> Form.asked_at e forms <> []) events
    | Event_forms { user; replies }
    | Profile { user; replies; _ }
    | Address { user; replies; _ }
    | Confirm { user; replies; _ } ->
        asked forms user replies <> []
  in
  (List.length (earlier forms t) + 1, if questioned then 5 else 4)
