open Domain.Form
open Common
open Basic
open Basic.GADT

let id_codec = Tool.Codec.map id_to_int (fun v -> Id v) int_codec

module Model =
  Make
    (struct
      include Domain.Form

      type 'k t = 'k form
    end)
    (struct
      let name : type a. a field -> string = function Title -> "title"
      let wire : type a. a field -> a wire = function Title -> One text_codec
    end)

let encode = Model.encode
let title = strict Model.names (fun fields -> Model.field fields Title)

let decode ~owner fields =
  title fields
  |> Result.map (fun title ->
      ({ id = (); owner; builtin = None; title; questions = [] } : draft form))

let direction_codec =
  Tool.Codec.enum
    ~all:Domain.Form.[ Up; Down ]
    (function Domain.Form.Up -> "up" | Down -> "down")

let direction = "direction"

let move =
  strict [ direction ] (fun fields -> one direction_codec fields direction)
