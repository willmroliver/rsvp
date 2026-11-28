module Questions = Question
module Guests = Guest
module Households = Household
open Domain
open Domain.Rsvp
module A = Answer
open Common
open Basic
module Lists = Proof.Lists

let status_codec =
  Tool.Codec.enum ~all:statuses (function
    | Coming -> "coming"
    | NotComing -> "not_coming")

let status_name g e =
  Printf.sprintf "status-%d-%d" (Guest.id_to_int g) (Event.id_to_int e)

let answer_name g q =
  Printf.sprintf "answer-%d-%d" (Guest.id_to_int g) (Question.id_to_int q)

let answer fields guest (Question.Question q) =
  let name = answer_name guest q.id in
  (Questions.answer_codec q.kind).decode (Decode.values fields name)
  |> Result.map_error (fun e -> Error.one name (Invalid e))
  |> Result.map (fun value ->
      A.Answer { guest; question = q.id; kind = q.kind; value })

let answer_names id = List.map (fun q -> answer_name id (Question.id q))

let profile id questions =
  strict
    (Guests.Model.names @ answer_names id questions)
    (fun fields ->
      let open Decode in
      let+ guest = Guests.parse fields
      and+ answers = all (List.map (answer fields id) questions) in
      (guest, answers))

let decode (household : Household.t) forms fields =
  let guests =
    List.map (fun (g : _ Guest.guest) -> g.id) (Lists.to_list household.guests)
  in
  let each f =
    List.concat_map (fun g -> List.concat_map (f g) household.invited) guests
  in
  let names =
    each (fun g e -> status_name g e :: answer_names g (Form.asked_at e forms))
  in
  let responses =
    each (fun guest event ->
        [
          one status_codec fields (status_name guest event)
          |> Result.map (fun status -> { guest; event; status });
        ])
  in
  let answers =
    List.concat_map
      (function
        | Ok { guest; event; status = Coming } ->
            List.map (answer fields guest) (Form.asked_at event forms)
        | Ok _ | Error _ -> [])
      responses
  in
  Result.bind
    (let open Decode in
     let+ () = only names fields
     and+ responses = all responses
     and+ answers = all answers in
     (responses, answers))
    (fun (responses, answers) ->
      submit household responses answers
      |> Option.to_result
           ~none:
             (Error.one Households.invited (Invalid "not invited to anything")))

let encode responses answers =
  List.map
    (fun r -> (status_name r.guest r.event, status_codec.encode r.status))
    responses
  @ List.concat_map
      (fun (A.Answer a) ->
        List.map
          (fun v -> (answer_name a.guest a.question, v))
          ((Questions.answer_codec a.kind).encode a.value))
      answers

let version_name = "version"

let version responses answers =
  encode responses answers
  |> List.map (fun (k, v) ->
      Printf.sprintf "%d:%s%d:%s" (String.length k) k (String.length v) v)
  |> List.sort String.compare |> String.concat "" |> Digest.string
  |> Digest.to_hex

let posted household forms ~current fields =
  let open Decode in
  let+ seen = one Tool.Codec.identity fields version_name
  and+ submission =
    decode household forms (List.remove_assoc version_name fields)
  in
  if seen = current then Some submission else None

let read questions guest question value =
  match List.find_opt (fun q -> Question.id q = question) questions with
  | Some (Question.Question q) ->
      (Questions.stored q.kind).decode value
      |> Result.map (fun value ->
          A.Answer { guest; question; kind = q.kind; value })
  | None -> Error "unknown question"
