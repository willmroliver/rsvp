module Lists = Platform.Proof.Lists
module Decode = Platform.Encoding.Decode

type stage =
  | Attending
  | Event_forms of { forms : Form.id Form.t Lists.non_empty }
  | Profile of { answers : Form.Answer.t list }
  | Address of { answers : Form.Answer.t list; profile : Form.Answer.t list }
  | Confirm of {
      answers : Form.Answer.t list;
      profile : Form.Answer.t list;
      address : Address.complete Address.t option;
    }

type t = { user : User.id User.t; event_users : Event.user list; stage : stage }

let start (user : _ User.t) event_users =
  match Event.replied event_users with
  | [] ->
      Option.map
        (fun _ -> { user; event_users; stage = Attending })
        (Lists.of_list event_users)
  | _ :: _ -> None

let asking t =
  match Lists.of_list (Event.forms t.event_users) with
  | Some forms -> { t with stage = Event_forms { forms } }
  | None -> { t with stage = Profile { answers = [] } }

let next t ~respond ~answer ~profile ~address =
  let open Decode in
  match t.stage with
  | Attending ->
      let+ event_users =
        all
          (List.map
             (fun (r : Event.user) ->
               let+ response = respond r in
               { r with response = Some response })
             t.event_users)
      in
      asking { t with event_users }
  | Event_forms { forms } ->
      let+ answers =
        all (List.map (answer t.user.id) (Form.questions (Lists.to_list forms)))
      in
      { t with stage = Profile { answers } }
  | Profile { answers } ->
      let+ profile = profile in
      { t with stage = Address { answers; profile } }
  | Address { answers; profile } ->
      let+ address = address in
      { t with stage = Confirm { answers; profile; address } }
  | Confirm _ -> Ok t

let back t =
  match t.stage with
  | Attending -> None
  | Event_forms _ -> Some { t with stage = Attending }
  | Profile _ -> (
      match asking t with
      | { stage = Event_forms _; _ } as forms -> Some forms
      | _ -> Some { t with stage = Attending })
  | Address { answers; _ } -> Some { t with stage = Profile { answers } }
  | Confirm { answers; profile; _ } ->
      Some { t with stage = Address { answers; profile } }

let rec earlier t =
  Option.fold ~none:[] ~some:(fun p -> earlier p @ [ p ]) (back t)

let progress t =
  let forms =
    match t.stage with
    | Attending ->
        List.concat_map (fun (r : Event.user) -> r.event.forms) t.event_users
    | _ -> Event.forms t.event_users
  in
  ( List.length (earlier t) + 1,
    match Form.questions forms with [] -> 4 | _ :: _ -> 5 )
