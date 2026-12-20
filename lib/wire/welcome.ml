module Events = Event
module Answers = Form.Answer
module Addresses = Address
module Contacts = Contact
module Auths = Auth
open Domain
open Platform.Encoding
open Decode

let stage_name = "stage"
let action_name = "action"

let name (t : Welcome.t) =
  match t.stage with
  | Attending focus ->
      "attending-"
      ^ Events.id_codec.encode (Platform.Proof.Lists.here focus).event.id
  | Replied { step = Event_forms _; _ } -> "event-forms"
  | Replied { step = Profile _; _ } -> "profile"
  | Replied { step = Address _; _ } -> "address"
  | Replied { step = Confirm _; _ } -> "confirm"

type action = Next | Back | Change of string | Send | Skip

let action_codec =
  Codec.
    {
      encode =
        (function
        | Next -> "next"
        | Back -> "back"
        | Send -> "send"
        | Skip -> "skip"
        | Change stage -> "change:" ^ stage);
      decode =
        (function
        | "next" -> Ok Next
        | "back" -> Ok Back
        | "send" -> Ok Send
        | "skip" -> Ok Skip
        | s -> (
            match String.split_on_char ':' s with
            | [ "change"; stage ] -> Ok (Change stage)
            | _ -> Error ("not an action: " ^ s)));
    }

let names profile (t : Welcome.t) =
  let user = t.user.id in
  match t.stage with
  | Attending focus ->
      [ Events.response_name user (Platform.Proof.Lists.here focus).event.id ]
  | Replied { step = Event_forms { forms }; _ } ->
      Answers.names user (Form.questions (Platform.Proof.Lists.to_list forms))
  | Replied { step = Profile _; _ } -> Answers.names user profile
  | Replied { step = Address _; _ } -> Addresses.Model.names
  | Replied { step = Confirm _; _ } -> []

let next profile fields (t : Welcome.t) =
  Welcome.next t
    ~respond:(fun r ->
      Field.one Events.response_codec fields
        (Events.response_name r.user.id r.event.id))
    ~answers:(fun questions ->
      all (List.map (Answers.decode fields t.user.id) questions))
    ~profile:(all (List.map (Answers.decode fields t.user.id) profile))
    ~address:(Addresses.parse_optional fields)

let rec path profile fields (t : Welcome.t) =
  t
  ::
  (match t.stage with
  | Replied { step = Confirm _; _ } -> []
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
  let* action = Field.one action_codec fields action_name in
  match action with
  | Next -> next profile fields here |> Result.map (fun t -> (Next, t))
  | Back -> Ok (Back, Option.value ~default:here (Welcome.back here))
  | Change stage ->
      Ok
        ( Change stage,
          named stage (Welcome.earlier here) |> Option.value ~default:here )
  | Send -> (
      match here.stage with
      | Replied { step = Confirm _; _ } -> Ok (Send, here)
      | _ -> Error (Error.one action_name (Invalid "not ready to send")))
  | Skip -> Error (Error.one action_name (Invalid "nothing to skip"))

let contact_name = function Welcome.Asking -> "email" | Checking _ -> "code"

let contact fields =
  let* stage = Field.one Codec.identity fields stage_name in
  if stage = contact_name Asking then Ok Welcome.Asking
  else
    Result.map
      (fun e -> Welcome.Checking e)
      (Field.one Contacts.email_codec fields Auths.address)
