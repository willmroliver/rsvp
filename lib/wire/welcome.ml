module Replies = Rsvp
module Addresses = Address
open Domain
open Platform.Encoding

let stage_name = "stage"
let action_name = "action"

let name = function
  | Welcome.Attending _ -> "attending"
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

let names forms profile t =
  let user = (Welcome.user t).id in
  match t with
  | Welcome.Attending { events; _ } ->
      List.map (Replies.status_name user) events
  | Event_forms { user = u; replies } ->
      Replies.answer_names user (Form.questions (Welcome.asked forms u replies))
  | Profile _ -> Replies.answer_names user profile
  | Address _ -> Addresses.Model.names
  | Confirm _ -> []

let next forms profile fields t =
  let user = (Welcome.user t).id in
  let answers questions =
    Decode.all (List.map (Replies.answer fields user) questions)
  in
  let reply event =
    Field.one Replies.status_codec fields (Replies.status_name user event)
    |> Result.map (fun status -> ({ user; event; status } : Rsvp.response))
  in
  let step parsed transition =
    Result.bind parsed (fun v ->
        transition v
        |> Option.to_result
             ~none:(Error.one stage_name (Invalid "answered out of order")))
  in
  match t with
  | Welcome.Attending { events; _ } ->
      step (Decode.all (List.map reply events)) (Welcome.attend forms t)
  | Event_forms { user = u; replies } ->
      step
        (answers (Form.questions (Welcome.asked forms u replies)))
        (Welcome.answer forms t)
  | Profile _ -> step (answers profile) (Welcome.profile t)
  | Address _ -> step (Addresses.parse_optional fields) (Welcome.address t)
  | Confirm _ -> Ok t

let rec reach forms profile fields stage t =
  match t with
  | _ when name t = stage -> t
  | Welcome.Confirm _ -> t
  | _ ->
      Result.fold
        ~error:(fun _ -> t)
        ~ok:(reach forms profile fields stage)
        (next forms profile fields t)

let at forms profile fields t =
  reach forms profile fields
    (Field.one Codec.identity fields stage_name |> Result.value ~default:"")
    t

let move forms profile fields t =
  let here = at forms profile fields t in
  Result.bind (Field.one action_codec fields action_name) (function
    | Next -> next forms profile fields here |> Result.map (fun t -> (Next, t))
    | Back -> Ok (Back, Option.value ~default:here (Welcome.back forms here))
    | Change stage ->
        Ok
          ( Change stage,
            List.find_opt (fun t -> name t = stage) (Welcome.earlier forms here)
            |> Option.value ~default:here )
    | Send -> (
        match here with
        | Confirm _ -> Ok (Send, here)
        | _ -> Error (Error.one action_name (Invalid "not ready to send"))))
