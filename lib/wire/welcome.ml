open Encoding
open Decode

let stage_name = "stage"
let action_name = "action"

let encode_name : Domain.Welcome.Name.t -> string = function
  | Attending e -> "attending-" ^ Event.id_codec.encode e
  | Event_forms -> "event-forms"
  | Profile -> "profile"
  | Address -> "address"
  | Confirm -> "confirm"

let name t = encode_name (Domain.Welcome.name t)

type journey = [ `Next | `Back | `Change of Domain.Welcome.Name.t | `Send ]
type contact = [ `Next | `Back | `Skip ]
type action = [ journey | contact ]

let encode_action : [< action ] -> string = function
  | `Next -> "next"
  | `Back -> "back"
  | `Send -> "send"
  | `Skip -> "skip"
  | `Change stage -> "change:" ^ encode_name stage

let journey_codec t : (journey, string, string) Codec.t =
  Codec.enum
    ~all:
      (`Next :: `Back :: `Send
      :: List.map (fun stage -> `Change stage) (Domain.Welcome.journey t))
    encode_action

let contact_codec : (contact, string, string) Codec.t =
  Codec.enum ~all:[ `Next; `Back; `Skip ] encode_action

let names profile (t : Domain.Welcome.t) =
  let user = t.user.id in
  match t.stage with
  | Attending focus ->
      [ Event.response_name user (Proof.Lists.here focus).event.id ]
  | Replied { step = Event_forms { forms }; _ } ->
      Form.Answer.names user (Domain.Form.questions (Proof.Lists.to_list forms))
  | Replied { step = Profile _; _ } -> Form.Answer.names user profile
  | Replied { step = Address _; _ } -> Address.Model.names
  | Replied { step = Confirm _; _ } -> []

let next profile fields (t : Domain.Welcome.t) =
  Domain.Welcome.next t
    ~respond:(fun r ->
      Field.one Event.response_codec fields
        (Event.response_name r.user.id r.event.id))
    ~answers:(fun questions ->
      all (List.map (Form.Answer.decode fields t.user.id) questions))
    ~profile:(all (List.map (Form.Answer.decode fields t.user.id) profile))
    ~address:(Address.parse_optional fields)

let rec path profile fields (t : Domain.Welcome.t) =
  t
  ::
  (match t.stage with
  | Replied { step = Confirm _; _ } -> []
  | _ ->
      Result.fold
        ~error:(fun _ -> [])
        ~ok:(path profile fields) (next profile fields t))

let at profile fields t =
  Option.value ~default:t
    (Option.bind
       (Result.to_option (Field.one Codec.identity fields stage_name))
       (fun stage ->
         List.find_opt (fun t -> name t = stage) (path profile fields t)))

let move profile fields (t : Domain.Welcome.t) =
  let here = at profile fields t in
  let* action = Field.one (journey_codec here) fields action_name in
  match action with
  | `Next -> next profile fields here |> Result.map (fun t -> (`Next, t))
  | `Back -> Ok (`Back, Option.value ~default:here (Domain.Welcome.back here))
  | `Change stage ->
      Ok
        ( `Change stage,
          Option.value ~default:here
            (List.find_opt
               (fun e -> Domain.Welcome.name e = stage)
               (Domain.Welcome.earlier here)) )
  | `Send -> (
      match here.stage with
      | Replied { step = Confirm _; _ } -> Ok (`Send, here)
      | _ -> Error (Error.one action_name (Invalid "not ready to send")))

let contact_stage =
  Codec.enum ~all:[ `Asking; `Checking ] (function
    | `Asking -> "email"
    | `Checking -> "code")

let contact_name = function
  | Domain.Welcome.Asking -> contact_stage.encode `Asking
  | Checking _ -> contact_stage.encode `Checking

let contact fields =
  let* stage = Field.one contact_stage fields stage_name in
  match stage with
  | `Asking -> Ok Domain.Welcome.Asking
  | `Checking ->
      Result.map
        (fun e -> Domain.Welcome.Checking e)
        (Field.one Contact.email_codec fields Auth.address)
