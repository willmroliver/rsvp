module Question = Question
module Answer = Answer
open Domain.Form
open Encoding
open Field
open Field.GADT

let id_codec = Encoding.Codec.map id_to_int (fun v -> Id v) int_codec
let tag = "form"

module Model =
  Make
    (struct
      include Domain.Form

      type 'id t = Language.t * 'id Domain.Form.t
    end)
    (struct
      let name : type a. a field -> string = function Title -> "title"
      let wire : type a. a field -> a wire = function Title -> One Text.codec
    end)

let title = strict Model.names (fun fields -> Model.field fields Title)

let decode language place fields =
  title fields
  |> Result.map (fun title ->
      ({
         id = ();
         place;
         title = Domain.Localised.make language title;
         questions = [];
       }
        : draft t))

let direction_codec =
  Encoding.Codec.enum
    ~all:Domain.Form.[ Up; Down ]
    (function Domain.Form.Up -> "up" | Down -> "down")

let direction = "direction"

let move =
  strict [ direction ] (fun fields -> one direction_codec fields direction)
