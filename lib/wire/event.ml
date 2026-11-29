open Domain.Event
open Platform.Encoding
open Field
open Field.GADT

let id_codec = Platform.Encoding.Codec.map id_to_int (fun v -> Id v) int_codec

module Model =
  Make
    (struct
      include Domain.Event

      type 'id t = Language.t * 'id Domain.Event.t
    end)
    (struct
      let name : type a. a field -> string = function
        | Title -> "title"
        | Schedule -> "schedule"
        | Venue -> "venue"
        | Description -> "description"

      let wire : type a. a field -> a wire = function
        | Title -> One Domain.Text.codec
        | Schedule -> Many Calendar.span_codec
        | Venue -> One Domain.Text.codec
        | Description -> One (optional Domain.Text.codec)
    end)

let encode language e =
  Model.encode (language, e) @ Address.Model.encode e.address

let parse language fields =
  let open Decode in
  let+ title = Model.field fields Title
  and+ schedule = Model.field fields Schedule
  and+ venue = Model.field fields Venue
  and+ description = Model.field fields Description
  and+ address = Address.parse_complete fields in
  ({
     id = ();
     title = Domain.Localised.make language title;
     schedule;
     venue;
     address;
     description = Option.map (Domain.Localised.make language) description;
     forms = [];
   }
    : draft t)

let decode language =
  strict (Model.names @ Address.Model.names) (parse language)

let response_codec =
  Codec.enum ~all:responses (function
    | Accepted -> "accepted"
    | Declined -> "declined")

let response_name u e =
  Printf.sprintf "response-%d-%d" (Domain.User.id_to_int u) (id_to_int e)

let responses users fields =
  let open Decode in
  Result.bind
    (let+ () =
       only
         (List.concat_map
            (fun r ->
              response_name r.user.id r.event.id
              :: Form.Answer.names r.user.id
                   (Domain.Form.questions r.event.forms))
            users)
         fields
     and+ users =
       all
         (List.map
            (fun r ->
              let+ response =
                one response_codec fields (response_name r.user.id r.event.id)
              in
              { r with response = Some response })
            users)
     in
     users)
    (fun users ->
      let+ answers =
        all
          (List.concat_map
             (fun r ->
               List.map
                 (Form.Answer.decode fields r.user.id)
                 (Domain.Form.questions (forms [ r ])))
             users)
      in
      (users, answers))

let encode_responses users answers =
  List.filter_map
    (fun r ->
      Option.map
        (fun response ->
          (response_name r.user.id r.event.id, response_codec.encode response))
        r.response)
    users
  @ Form.Answer.encode answers

let version_name = "version"

let version users answers =
  encode_responses users answers
  |> List.map (fun (k, v) ->
      Printf.sprintf "%d:%s%d:%s" (String.length k) k (String.length v) v)
  |> List.sort String.compare |> String.concat "" |> Digest.string
  |> Digest.to_hex

let posted events ~current fields =
  let open Decode in
  let+ seen = one Codec.identity fields version_name
  and+ replies = responses events (List.remove_assoc version_name fields) in
  if seen = current then Some replies else None
