open Tyxml.Html
open Entry
module Error = Encoding.Error

type input = Text | Email | Tel | Number | Code

type _ t =
  | Input : { kind : input; placeholder : string } -> 'a t
  | Area : { placeholder : string } -> 'a t
  | Choice : ('a * string) list -> 'a t
  | Segments : ('a * string) list -> 'a t
  | Checks : ('e * string) list -> 'e list t
  | Span : { from : string; until : string } -> 'a t

let message : type a. Words.t -> a t -> Error.reason -> string =
 fun words widget reason ->
  match (widget, reason) with
  | (Choice _ | Segments _ | Checks _), _ -> words.choose_an_option
  | Input { kind = Email; _ }, Invalid _ -> words.valid_email
  | Input { kind = Tel; _ }, Invalid _ -> words.valid_phone
  | Input { kind = Number; _ }, Invalid _ -> words.number_in_range
  | Span _, _ -> words.valid_start_and_end
  | _, Duplicate -> words.only_one_answer
  | _, Unexpected -> words.unexpected_answer
  | _, (Missing | Invalid _) -> words.fill_this_in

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
  let text ?(a = []) kind placeholder =
    input ~a:((a_input_type kind :: a_value value :: a) @ attrs placeholder) ()
  in
  let choices ?look kind options =
    Choices.view ?look ~kind ~name ~id ~legend:label ?error ~chosen:current
      options
  in
  match widget with
  | Input { kind; placeholder } ->
      Field.labelled ~label ~id ?error
        (match kind with
        | Text -> text `Text placeholder
        | Email -> text `Email placeholder
        | Tel -> text `Tel placeholder
        | Number -> text `Number placeholder
        | Code ->
            text
              ~a:
                [
                  a_inputmode `Numeric;
                  a_autocomplete (`Tokens [ "one-time-code" ]);
                ]
              `Text placeholder)
  | Area { placeholder } ->
      Field.labelled ~label ~id ?error
        (textarea ~a:(attrs placeholder) (txt value))
  | Choice options ->
      choices `Radio (List.map (fun (v, t) -> (wire v, t)) options)
  | Segments options ->
      choices ~look:Segments `Radio
        (List.map (fun (v, t) -> (wire v, t)) options)
  | Checks options ->
      choices `Checkbox (List.map (fun (e, t) -> (wire [ e ], t)) options)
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
