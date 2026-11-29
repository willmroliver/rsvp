module Events = Event
module Answers = Form.Answer
module Addresses = Address
open Domain
open Platform.Encoding

let stage_name = "stage"
let action_name = "action"

let name (t : Welcome.t) =
  match t.stage with
  | Attending -> "attending"
  | Event_forms _ -> "event-forms"
  | Profile _ -> "profile"
  | Address _ -> "address"
  | Confirm _ -> "confirm"

type action = Next | Back | Change of string | Send

let action_codec =
  Codec.
    {
      encode =
        (function
        | Next -> "next"
        | Back -> "back"
        | Send -> "send"
        | Change stage -> "change:" ^ stage);
      decode =
        (function
        | "next" -> Ok Next
        | "back" -> Ok Back
        | "send" -> Ok Send
        | s -> (
            match String.split_on_char ':' s with
            | [ "change"; stage ] -> Ok (Change stage)
            | _ -> Error ("not an action: " ^ s)));
    }

let names profile (t : Welcome.t) =
  let user = t.user.id in
  match t.stage with
  | Attending ->
      List.map
        (fun (r : Event.user) -> Events.response_name user r.event.id)
        t.event_users
  | Event_forms { forms } ->
      Answers.names user (Form.questions (Platform.Proof.Lists.to_list forms))
  | Profile _ -> Answers.names user profile
  | Address _ -> Addresses.Model.names
  | Confirm _ -> []

let next profile fields (t : Welcome.t) =
  Welcome.next t
    ~respond:(fun r ->
      Field.one Events.response_codec fields
        (Events.response_name r.user.id r.event.id))
    ~answer:(Answers.decode fields)
    ~profile:(Decode.all (List.map (Answers.decode fields t.user.id) profile))
    ~address:(Addresses.parse_optional fields)

let rec path profile fields (t : Welcome.t) =
  t
  ::
  (match t.stage with
  | Confirm _ -> []
  | _ ->
      Result.fold
        ~error:(fun _ -> [])
        ~ok:(path profile fields) (next profile fields t))

let named stage = List.find_opt (fun t -> name t = stage)

let at profile fields t =
  Option.value ~default:t
    (Option.bind
       (Result.to_option (Field.one Codec.identity fields stage_name))
       (fun stage -> named stage (path profile fields t)))

let move profile fields (t : Welcome.t) =
  let here = at profile fields t in
  Result.bind (Field.one action_codec fields action_name) (function
    | Next -> next profile fields here |> Result.map (fun t -> (Next, t))
    | Back -> Ok (Back, Option.value ~default:here (Welcome.back here))
    | Change stage ->
        Ok
          ( Change stage,
            named stage (Welcome.earlier here) |> Option.value ~default:here )
    | Send -> (
        match here.stage with
        | Confirm _ -> Ok (Send, here)
        | _ -> Error (Error.one action_name (Invalid "not ready to send"))))
