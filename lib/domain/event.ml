type id = Event_id.t = Id of int
type draft = unit

let id_to_int (Id id) = id

type 'id t = {
  id : 'id;
  title : Text.t Localised.t;
  schedule : Calendar.span;
  venue : Text.t;
  address : Address.complete Address.t;
  description : Text.t Localised.t option;
  forms : Form.id Form.t list;
}

type _ field =
  | Title : Text.t field
  | Schedule : Calendar.span field
  | Venue : Text.t field
  | Description : Text.t option field

type any = Any : _ field -> any

let all = [ Any Title; Any Schedule; Any Venue; Any Description ]

let get : type a. Language.t * _ t -> a field -> a =
 fun (language, e) -> function
  | Title -> Localised.get language e.title
  | Schedule -> e.schedule
  | Venue -> e.venue
  | Description -> Option.map (Localised.get language) e.description

let update language old (e : draft t) =
  let edit text = Localised.update language (Localised.get language text) in
  {
    e with
    id = old.id;
    forms = old.forms;
    title = edit e.title old.title;
    description =
      Option.map
        (fun d -> Option.fold ~none:d ~some:(edit d) old.description)
        e.description;
  }

type response = Accepted | Declined
type user = { user : User.id User.t; event : id t; response : response option }

let responses = [ Accepted; Declined ]

let forms users =
  List.concat_map
    (fun r ->
      match r.response with
      | Some Accepted ->
          List.filter_map
            (fun (f : _ Form.t) ->
              Option.map (fun _ -> f) (Proof.Lists.of_list f.questions))
            r.event.forms
      | Some Declined | None -> [])
    users

let accepted users =
  List.filter_map
    (fun r ->
      match r.response with
      | Some Accepted -> Some r.user
      | Some Declined | None -> None)
    users

let replied users = List.filter_map (fun r -> r.response) users

let calendar users =
  List.filter_map
    (fun r ->
      match r.response with
      | Some Declined -> None
      | Some Accepted | None -> Some r.event)
    users

let countdown ~today users =
  List.filter_map
    (fun (e : _ t) ->
      let days = Calendar.days today e.schedule.from.date in
      if days < 0 then None else Some days)
    (calendar users)
  |> List.sort Int.compare
  |> function
  | [] -> None
  | days :: _ -> Some days

let tally users =
  List.map
    (fun response ->
      ( response,
        List.length (List.filter (fun r -> r.response = response) users) ))
    (List.map Option.some responses @ [ None ])

let asked (form : _ Form.t) event_users id people =
  match form.place with
  | Form.Event e ->
      List.filter_map
        (fun person ->
          Option.map
            (fun _ -> person)
            (List.find_opt
               (fun r ->
                 r.event.id = e
                 && r.user.id = id person
                 && r.response = Some Accepted)
               event_users))
        people
  | Builtin _ | Alone -> people

module Scope = struct
  type t = Event of id | Form of Form.id
end
