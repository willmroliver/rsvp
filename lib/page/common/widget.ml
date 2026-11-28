open Tyxml.Html
open Html
open Component
open Entry
module Error = Wire.Common.Error

type input = Text | Email | Tel | Number

type _ t =
  | Input : { kind : input; placeholder : string } -> 'a t
  | Area : { placeholder : string } -> 'a t
  | Choice : ('a * string) list -> 'a t
  | Checks : ('e * string) list * ('e list -> 'a) -> 'a t
  | Span : { from : string; until : string } -> 'a t
  | Hidden : 'a t

let message : type a. a t -> Error.reason -> string =
 fun widget reason ->
  match (widget, reason) with
  | (Choice _ | Checks _), _ -> "Please choose an option"
  | Input { kind = Email; _ }, Invalid _ -> "Please enter a valid email address"
  | Input { kind = Tel; _ }, Invalid _ ->
      "Please enter a valid phone number, e.g. +44 7700 900000"
  | Input { kind = Number; _ }, Invalid _ -> "Please enter a number in range"
  | Span _, _ -> "Please give a valid start and end"
  | _, Duplicate -> "Please give only one answer"
  | _, Unexpected -> "Unexpected answer"
  | _, (Missing | Invalid _) -> "Please fill this in"

let render : type a.
    ?scope:string ->
    name:string ->
    label:string ->
    encode:(a -> string list) ->
    a t ->
    Entry.t ->
    _ elt =
 fun ?scope ~name ~label ~encode widget entry ->
  let wire v = match encode v with s :: _ -> s | [] -> "" in
  let current = values entry name in
  let value = value entry name in
  let error = reason entry name |> Option.map (message widget) in
  let id =
    Forms.field_id
      (Option.fold ~none:name ~some:(fun s -> s ^ "-" ^ name) scope)
  in
  let attrs placeholder =
    [ a_name name; a_id id; a_placeholder placeholder ]
    @ Field.described id error
  in
  let text kind placeholder =
    input ~a:(a_input_type kind :: a_value value :: attrs placeholder) ()
  in
  let choices kind options =
    Choices.view ~kind ~name ~id ~legend:label ?error ~chosen:current options
  in
  match widget with
  | Input { kind; placeholder } ->
      Field.labelled ~label ~id ?error
        (text
           (match kind with
           | Text -> `Text
           | Email -> `Email
           | Tel -> `Tel
           | Number -> `Number)
           placeholder)
  | Area { placeholder } ->
      Field.labelled ~label ~id ?error
        (textarea ~a:(attrs placeholder) (txt value))
  | Choice options ->
      choices `Radio (List.map (fun (v, t) -> (wire v, t)) options)
  | Checks (options, collect) ->
      choices `Checkbox
        (List.map (fun (e, t) -> (wire (collect [ e ]), t)) options)
  | Span { from; until } ->
      let nth n = Option.value ~default:"" (List.nth_opt current n) in
      let part n text =
        let id = id ^ "-" ^ string_of_int n in
        Tyxml.Html.label
          ~a:[ a_label_for id ]
          [
            txt text;
            input
              ~a:
                [
                  a_input_type `Datetime_local;
                  a_name name;
                  a_id id;
                  a_value (nth n);
                ]
              ();
          ]
      in
      Field.fieldset ~legend:label ~id ?error [ part 0 from; part 1 until ]
  | Hidden -> Forms.hidden (name, value)
