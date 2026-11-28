module Questions = Question
module Users = User
module Households = Household
open Domain
open Domain.Rsvp
module A = Answer
open Platform.Encoding
open Field
module Lists = Platform.Proof.Lists

let status_codec =
  Platform.Encoding.Codec.enum ~all:statuses (function
    | Coming -> "coming"
    | NotComing -> "not_coming")

let status_name g e =
  Printf.sprintf "status-%d-%d" (User.id_to_int g) (Event.id_to_int e)

let answer_name g q =
  Printf.sprintf "answer-%d-%d" (User.id_to_int g) (Question.id_to_int q)

let answer fields user (Question.Question q) =
  let name = answer_name user q.id in
  (Questions.answer_codec q.kind).decode (Decode.values fields name)
  |> Result.map_error (fun e -> Error.one name (Invalid e))
  |> Result.map (fun value ->
      A.Answer { user; question = q.id; kind = q.kind; value })

let answer_names id = List.map (fun q -> answer_name id (Question.id q))

let profile id questions =
  strict
    (Users.Model.names @ answer_names id questions)
    (fun fields ->
      let open Decode in
      let+ user = Users.parse fields
      and+ answers = all (List.map (answer fields id) questions) in
      (user, answers))

let decode (household : Household.t) forms fields =
  let users =
    List.map (fun (g : _ User.user) -> g.id) (Lists.to_list household.users)
  in
  let each f =
    List.concat_map (fun g -> List.concat_map (f g) household.invited) users
  in
  let names =
    each (fun g e -> status_name g e :: answer_names g (Form.asked_at e forms))
  in
  let responses =
    each (fun user event ->
        [
          one status_codec fields (status_name user event)
          |> Result.map (fun status -> { user; event; status });
        ])
  in
  let answers =
    List.concat_map
      (function
        | Ok { user; event; status = Coming } ->
            List.map (answer fields user) (Form.asked_at event forms)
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
      submit household forms responses answers
      |> Option.to_result
           ~none:
             (Error.one Households.invited (Invalid "not invited to anything")))

let encode responses answers =
  List.map
    (fun r -> (status_name r.user r.event, status_codec.encode r.status))
    responses
  @ List.concat_map
      (fun (A.Answer a) ->
        List.map
          (fun v -> (answer_name a.user a.question, v))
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
  let+ seen = one Platform.Encoding.Codec.identity fields version_name
  and+ submission =
    decode household forms (List.remove_assoc version_name fields)
  in
  if seen = current then Some submission else None

let read questions user question value =
  match List.find_opt (fun q -> Question.id q = question) questions with
  | Some (Question.Question q) ->
      (Questions.stored q.kind).decode value
      |> Result.map (fun value ->
          A.Answer { user; question; kind = q.kind; value })
  | None -> Error "unknown question"
