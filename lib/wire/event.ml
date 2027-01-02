open Domain.Event
open Encoding
open Decode
open Field
open Field.GADT

let id_codec = Encoding.Codec.map Id.to_int Id.of_int int_codec
let prefix = "event"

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
        | Title -> One Text.codec
        | Schedule -> Many Calendar.span_codec
        | Venue -> One Text.codec
        | Description -> One (optional Text.codec)
    end)

let encode language e =
  Model.encode (language, e)
  @ Address.Model.encode (Domain.Address.partial e.address)

let parse language fields =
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
  Printf.sprintf "response-%d-%d" (Domain.User.Id.to_int u) (Id.to_int e)

let responses event_users fields =
  let* event_users =
    let+ () =
      only
        (List.concat_map
           (fun r ->
             response_name r.user.id r.event.id
             :: Form.Answer.names r.user.id
                  (Domain.Form.questions r.event.forms))
           event_users)
        fields
    and+ event_users =
      all
        (List.map
           (fun r ->
             let+ response =
               one response_codec fields (response_name r.user.id r.event.id)
             in
             { r with response = Some response })
           event_users)
    in
    event_users
  in
  let+ answers =
    all
      (List.concat_map
         (fun r ->
           List.map
             (Form.Answer.decode fields r.user.id)
             (Domain.Form.questions (forms [ r ])))
         event_users)
  in
  (event_users, answers)

let encode_responses event_users answers =
  List.filter_map
    (fun r ->
      Option.map
        (fun response ->
          (response_name r.user.id r.event.id, response_codec.encode response))
        r.response)
    event_users
  @ Form.Answer.encode answers

let version = "version"

let digest event_users answers =
  encode_responses event_users answers
  |> List.map (fun (k, v) ->
      Printf.sprintf "%d:%s%d:%s" (String.length k) k (String.length v) v)
  |> List.sort String.compare |> String.concat "" |> Digest.string
  |> Digest.to_hex

let posted event_users ~current fields =
  let+ seen = one Codec.identity fields version
  and+ replies = responses event_users (List.remove_assoc version fields) in
  if seen = current then Some replies else None
