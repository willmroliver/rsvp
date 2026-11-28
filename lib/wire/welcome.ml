module Replies = Rsvp
module Addresses = Address
open Domain
open Platform.Encoding
module Lists = Platform.Proof.Lists

let step_name = "step"
let go_name = "go"

let users (h : Household.t) =
  List.map (fun (u : _ User.user) -> u.id) (Lists.to_list h.users)

let person = Codec.map User.id_to_int (fun i -> User.Id i) Field.int_codec

let step_codec =
  let each = function
    | Welcome.Greeting -> "greeting"
    | Attending u -> "attending-" ^ person.encode u
    | Asking u -> "asking-" ^ person.encode u
    | About u -> "about-" ^ person.encode u
    | Address -> "address"
    | Review -> "review"
  in
  Codec.
    {
      encode = each;
      decode =
        (fun s ->
          match String.split_on_char '-' s with
          | [ "greeting" ] -> Ok Welcome.Greeting
          | [ "address" ] -> Ok Address
          | [ "review" ] -> Ok Review
          | [ kind; id ] ->
              Result.bind (person.decode id) (fun u ->
                  match kind with
                  | "attending" -> Ok (Welcome.Attending u)
                  | "asking" -> Ok (Asking u)
                  | "about" -> Ok (About u)
                  | _ -> Error ("not a step: " ^ s))
          | _ -> Error ("not a step: " ^ s));
    }

type go = Next | Back | Send | To of Welcome.step

let go_codec =
  Codec.
    {
      encode =
        (function
        | Next -> "next"
        | Back -> "back"
        | Send -> "send"
        | To s -> "to:" ^ step_codec.encode s);
      decode =
        (function
        | "next" -> Ok Next
        | "back" -> Ok Back
        | "send" -> Ok Send
        | s -> (
            match String.split_on_char ':' s with
            | [ "to"; step ] ->
                Result.map (fun s -> To s) (step_codec.decode step)
            | _ -> Error ("not a direction: " ^ s)));
    }

let step fields =
  Field.one step_codec fields step_name
  |> Result.value ~default:Welcome.Greeting

let responses (h : Household.t) fields =
  List.concat_map
    (fun user ->
      List.filter_map
        (fun event ->
          Field.one Replies.status_codec fields (Replies.status_name user event)
          |> Result.to_option
          |> Option.map (fun status ->
              ({ user; event; status } : Rsvp.response)))
        h.invited)
    (users h)

let asked forms responses user =
  List.concat_map
    (fun (r : Rsvp.response) ->
      if r.user = user && r.status = Coming then Form.asked_at r.event forms
      else [])
    responses

let names (h : Household.t) forms profile fields = function
  | Welcome.Greeting | Review -> []
  | Attending u -> List.map (Replies.status_name u) h.invited
  | Asking u -> Replies.answer_names u (asked forms (responses h fields) u)
  | About u -> Replies.answer_names u profile
  | Address -> Addresses.Model.names

let check (h : Household.t) forms profile fields =
  let all rs = Result.map ignore (Decode.all rs) in
  function
  | Welcome.Greeting | Review -> Ok ()
  | Attending u ->
      all
        (List.map
           (fun e ->
             Field.one Replies.status_codec fields (Replies.status_name u e))
           h.invited)
  | Asking u ->
      all
        (List.map (Replies.answer fields u)
           (asked forms (responses h fields) u))
  | About u -> all (List.map (Replies.answer fields u) profile)
  | Address -> Result.map ignore (Addresses.parse_optional fields)

let parse (h : Household.t) forms profile fields =
  let rsvp =
    List.concat_map
      (fun u ->
        List.concat_map
          (fun e ->
            Replies.status_name u e
            :: Replies.answer_names u (Form.asked_at e forms))
          h.invited)
      (users h)
  in
  let open Decode in
  let+ submission =
    Replies.decode h forms (List.filter (fun (k, _) -> List.mem k rsvp) fields)
  and+ profiles =
    all
      (List.map
         (fun u ->
           let+ answers = all (List.map (Replies.answer fields u) profile) in
           (u, answers))
         (users h))
  and+ address = Addresses.parse_optional fields in
  (submission, profiles, address)

let decode h forms profile ~current fields =
  let open Decode in
  let+ seen = Field.one Codec.identity fields Replies.version_name
  and+ parsed = parse h forms profile fields in
  if seen = current then Some parsed else None

let move h forms profile ~current fields =
  let at = step fields in
  let steps = Welcome.steps h forms (responses h fields) in
  let show s = Welcome.Show (Option.value ~default:Welcome.Greeting s) in
  Result.bind (Field.one go_codec fields go_name) (function
    | Back -> Ok (show (Welcome.before at steps))
    | To s -> Ok (Welcome.Show s)
    | Next ->
        check h forms profile fields at
        |> Result.map (fun () -> show (Welcome.after at steps))
    | Send ->
        decode h forms profile ~current fields
        |> Result.map (fun x -> Welcome.Send x))
