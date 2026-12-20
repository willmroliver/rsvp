open Domain.Address
open Platform.Encoding
open Field
open Field.GADT

module Model =
  Make
    (Domain.Address)
    (struct
      let name : type a. a field -> string = function
        | Line1 -> "line_1"
        | Line2 -> "line_2"
        | City -> "city"
        | Country -> "country"
        | PostCode -> "post_code"

      let wire : type a. a field -> a wire = function
        | Line1 -> One (optional Domain.Text.codec)
        | Line2 -> One (optional Domain.Text.codec)
        | City -> One (optional Domain.Text.codec)
        | Country -> One (optional Domain.Text.codec)
        | PostCode -> One (optional Domain.Text.codec)
    end)

let parse fields =
  let open Decode in
  let+ line_1 = Model.field fields Line1
  and+ line_2 = Model.field fields Line2
  and+ city = Model.field fields City
  and+ country = Model.field fields Country
  and+ post_code = Model.field fields PostCode in
  partial ~line_1 ~line_2 ~city ~country ~post_code

let missing =
  Platform.Proof.Lists.map (fun (Any f) ->
      Error.{ field = Model.name f; reason = Missing })

let ( let* ) = Result.bind

let parse_complete fields =
  let* addr = parse fields in
  complete addr |> Result.map_error missing

let parse_optional fields =
  let* addr = parse fields in
  Domain.Address.all_or_nothing addr |> Result.map_error missing

let encode_optional a =
  Option.fold
    ~none:(List.map (fun n -> (n, "")) Model.names)
    ~some:Model.encode a

let decode = strict Model.names parse_optional
