open Domain.Household
open Platform.Encoding
open Field
open Field.GADT

let id_codec = Platform.Encoding.Codec.map id_to_int (fun v -> Id v) int_codec

module Model =
  Make
    (struct
      type 'k t = settings
      type 'a field = 'a Domain.Household.field
      type any = Domain.Household.any = Any : _ field -> any

      let all = all
      let get = get
    end)
    (struct
      let name : type a. a field -> string = function
        | Name -> "name"
        | Seats -> "seats"

      let wire : type a. a field -> a wire = function
        | Name -> One (optional Domain.Text.codec)
        | Seats -> One (bounded Seats.of_int Seats.to_int)
    end)

let encode s = Model.encode s @ Address.encode_optional s.address

let parse fields =
  let open Decode in
  let+ name = Model.field fields Name
  and+ seats = Model.field fields Seats
  and+ address = Address.parse_optional fields in
  { name; seats; address }

let decode = strict (Model.names @ Address.Model.names) parse
let invited = "events"

let decode_invited =
  strict [ invited ] (fun fields ->
      (many Event.id_codec).decode (Decode.values fields invited)
      |> Result.map_error (fun m -> Error.one invited (Invalid m)))
