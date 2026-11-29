open Platform.Encoding
open Field
module Scope = Domain.Event.Scope

module Name = struct
  let event = "event"
  let form = "form"
  let question = "question"
  let option = "option"
end

module Ordinal = Platform.Proof.Ints.Positive

type t = {
  scope : Scope.t;
  question : Domain.Form.Question.id option;
  option : Ordinal.t option;
}

let event_codec = optional Event.id_codec
let form_codec = optional Form.id_codec
let question_codec = optional Form.Question.id_codec
let option_codec = optional (bounded Ordinal.of_int Ordinal.to_int)

let scope event form =
  match (event, form) with
  | Some e, None -> Ok (Some (Scope.Event e))
  | None, Some f -> Ok (Some (Scope.Form f))
  | None, None -> Ok None
  | Some _, Some _ ->
      Error (Error.one Name.event (Invalid "give one event or one form"))

let decode =
  strict
    Name.[ event; form; question; option ]
    (fun fields ->
      let open Decode in
      Result.join
        (let+ event = one ~missing:"" event_codec fields Name.event
         and+ form = one ~missing:"" form_codec fields Name.form
         and+ question = one ~missing:"" question_codec fields Name.question
         and+ option = one ~missing:"" option_codec fields Name.option in
         Result.map
           (Option.map (fun scope -> { scope; question; option }))
           (scope event form)))

let encode_scope = function
  | Scope.Event e -> (Name.event, event_codec.encode (Some e))
  | Form f -> (Name.form, form_codec.encode (Some f))

let encode { scope; question; option } =
  encode_scope scope
  :: List.filter
       (fun (_, v) -> v <> "")
       [
         (Name.question, question_codec.encode question);
         (Name.option, option_codec.encode option);
       ]

let by_event =
  strict [ Name.event ] (fun fields ->
      one ~missing:"" event_codec fields Name.event)

let for_event e = [ encode_scope (Event e) ]
