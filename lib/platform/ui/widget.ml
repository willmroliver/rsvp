open Tyxml.Html
open Entry
module Error = Encoding.Error

type input = Text | Email | Tel | Number

type _ t =
  | Input : { kind : input; placeholder : string } -> 'a t
  | Area : { placeholder : string } -> 'a t
  | Choice : ('a * string) list -> 'a t
  | Checks : ('e * string) list * ('e list -> 'a) -> 'a t
  | Span : { from : string; until : string } -> 'a t
  | Hidden : 'a t

let message : type a. Words.t -> a t -> Error.reason -> string =
 fun words widget reason ->
  match (widget, reason) with
  | (Choice _ | Checks _), _ -> words.choose
  | Input { kind = Email; _ }, Invalid _ -> words.email
  | Input { kind = Tel; _ }, Invalid _ -> words.phone
  | Input { kind = Number; _ }, Invalid _ -> words.number
  | Span _, _ -> words.span
  | _, Duplicate -> words.duplicate
  | _, Unexpected -> words.unexpected
  | _, (Missing | Invalid _) -> words.missing

let render : type a.
    words:Words.t ->
    ?scope:string ->
    name:string ->
    label:string ->
    encode:(a -> string list) ->
    a t ->
    Entry.t ->
    _ elt =
 fun ~words ?scope ~name ~label ~encode widget entry ->
  let wire v = match encode v with s :: _ -> s | [] -> "" in
  let current = values entry name in
  let value = value entry name in
  let error = reason entry name |> Option.map (message words widget) in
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
