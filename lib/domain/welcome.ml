module Lists = Platform.Proof.Lists
module Decode = Platform.Encoding.Decode

type stage =
  | Attending of Event.user Lists.focus
  | Replied of { event_users : Event.user Lists.non_empty; step : step }

and step =
  | Event_forms of { forms : Form.id Form.t Lists.non_empty }
  | Profile of { answers : Form.Answer.t list }
  | Address of { answers : Form.Answer.t list; profile : Form.Answer.t list }
  | Confirm of {
      answers : Form.Answer.t list;
      profile : Form.Answer.t list;
      address : Address.complete Address.t option;
    }

type t = { user : User.id User.t; stage : stage }

let start (user : _ User.t) event_users =
  match Event.replied event_users with
  | [] ->
      Option.map
        (fun l -> { user; stage = Attending (Lists.first l) })
        (Lists.of_list event_users)
  | _ :: _ -> None

let event_users t =
  match t.stage with
  | Attending focus -> Lists.all focus
  | Replied { event_users; _ } -> event_users

let replied t event_users step =
  { t with stage = Replied { event_users; step } }

let asking event_users =
  match Lists.of_list (Event.forms (Lists.to_list event_users)) with
  | Some forms -> Event_forms { forms }
  | None -> Profile { answers = [] }

let next t ~respond ~answer ~profile ~address =
  let open Decode in
  match t.stage with
  | Attending focus -> (
      let r = Lists.here focus in
      let+ response = respond r in
      let focus = Lists.set { r with response = Some response } focus in
      match Lists.next focus with
      | Some focus -> { t with stage = Attending focus }
      | None ->
          let event_users = Lists.all focus in
          replied t event_users (asking event_users))
  | Replied { event_users; step } -> (
      match step with
      | Event_forms { forms } ->
          let+ answers =
            all
              (List.map (answer t.user.id)
                 (Form.questions (Lists.to_list forms)))
          in
          replied t event_users (Profile { answers })
      | Profile { answers } ->
          let+ profile = profile in
          replied t event_users (Address { answers; profile })
      | Address { answers; profile } ->
          let+ address = address in
          replied t event_users (Confirm { answers; profile; address })
      | Confirm _ -> Ok t)

let back t =
  match t.stage with
  | Attending focus ->
      Option.map
        (fun focus -> { t with stage = Attending focus })
        (Lists.previous focus)
  | Replied { event_users; step } -> (
      let attending = { t with stage = Attending (Lists.last event_users) } in
      match step with
      | Event_forms _ -> Some attending
      | Profile _ -> (
          match asking event_users with
          | Event_forms _ as forms -> Some (replied t event_users forms)
          | _ -> Some attending)
      | Address { answers; _ } ->
          Some (replied t event_users (Profile { answers }))
      | Confirm { answers; profile; _ } ->
          Some (replied t event_users (Address { answers; profile })))

let rec earlier t =
  Option.fold ~none:[] ~some:(fun p -> earlier p @ [ p ]) (back t)

let progress t =
  let event_users = Lists.to_list (event_users t) in
  let forms =
    match t.stage with
    | Attending _ ->
        List.concat_map (fun (r : Event.user) -> r.event.forms) event_users
    | Replied _ -> Event.forms event_users
  in
  ( List.length (earlier t) + 1,
    List.length event_users
    + match Form.questions forms with [] -> 3 | _ :: _ -> 4 )
