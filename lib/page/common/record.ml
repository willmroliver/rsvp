open Tyxml.Html
open Html
module Error = Wire.Strings.Common.Error

module type Spec = sig
  type 'k t
  type _ field
  type any = Any : _ field -> any

  val all : any list
  val get : 'k t -> 'a field -> 'a
  val name : 'a field -> string
  val encode_field : 'a field -> 'a -> (string * string) list
  val encode : _ t -> (string * string) list
  val label : 'a field -> string
  val widget : 'a field -> 'a Widget.t
  val show : 'a field -> 'a -> string
end

type state = { values : (string * string) list; errors : Error.errors option }

let blank = { values = []; errors = None }
let of_values values = { values; errors = None }
let invalid values errors = { values; errors = Some errors }
let has_errors state = Option.is_some state.errors
let optional show = Option.fold ~none:"" ~some:show

let message = function
  | Error.Missing -> "Please fill this in"
  | Duplicate -> "Please give only one answer"
  | Unexpected -> "Unexpected answer"
  | Invalid m -> m

module Make (S : Spec) = struct
  let filled r = of_values (S.encode r)

  let wire_value f v =
    match S.encode_field f v with (_, s) :: _ -> s | [] -> ""

  let field : type a. state -> a S.field -> _ elt =
   fun state f ->
    let name = S.name f in
    let current = Wire.Strings.Common.Decode.values state.values name in
    let value = match current with v :: _ -> v | [] -> "" in
    let error =
      Option.bind state.errors (fun es -> Error.for_field es name)
      |> Option.map message
    in
    let id = Forms.id name in
    let option ~kind (wire, text) =
      label
        [
          input
            ~a:
              ([
                 a_input_type kind;
                 a_name name;
                 a_value wire;
                 a_id (Forms.option_id name wire);
               ]
              @ if List.mem wire current then [ a_checked () ] else [])
            ();
          txt text;
        ]
    in
    match S.widget f with
    | Input { kind; placeholder } ->
        Html.Component.Field.labelled ~label:(S.label f) ~id ?error
          (input
             ~a:
               [
                 a_input_type
                   (match kind with
                   | Text -> `Text
                   | Email -> `Email
                   | Tel -> `Tel);
                 a_name name;
                 a_id id;
                 a_value value;
                 a_placeholder placeholder;
               ]
             ())
    | Area { placeholder } ->
        Html.Component.Field.labelled ~label:(S.label f) ~id ?error
          (textarea
             ~a:[ a_name name; a_id id; a_placeholder placeholder ]
             (txt value))
    | Choice options ->
        Html.Component.Field.fieldset ~legend:(S.label f) ?error
          (List.map
             (fun (v, text) -> option ~kind:`Radio (wire_value f v, text))
             options)
    | Checks (options, collect) ->
        Html.Component.Field.fieldset ~legend:(S.label f) ?error
          (List.map
             (fun (e, text) ->
               option ~kind:`Checkbox (wire_value f (collect [ e ]), text))
             options)
    | Reveal { prompt; placeholder } ->
        let open Html.Component in
        Toggle.view
          [
            Field.labelled ~label:(S.label f) ~id ?error
              (Stack.view ~dir:Row
                 [
                   label
                     [ Toggle.control ~checked:(value <> "") (); txt prompt ];
                   Toggle.on
                     [
                       input
                         ~a:
                           [
                             a_input_type `Text;
                             a_name name;
                             a_id id;
                             a_value value;
                             a_placeholder placeholder;
                           ]
                         ();
                     ];
                 ]);
          ]
    | Hidden -> input ~a:[ a_input_type `Hidden; a_name name; a_value value ] ()

  let form state = List.map (fun (S.Any f) -> field state f) S.all
  let show r f = S.show f (S.get r f)
  let headers = List.map (fun (S.Any f) -> S.label f)
  let cells fields r = List.map (fun (S.Any f) -> [ txt (show r f) ]) fields

  let details ?(fields = S.all) r =
    Component.Details.view
      (List.map (fun (S.Any f) -> (S.label f, show r f)) fields)
end
