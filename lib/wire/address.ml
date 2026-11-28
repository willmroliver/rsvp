open Domain.Address
open Common
open Basic
open Basic.GADT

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
        | Line1 -> One (optional text_codec)
        | Line2 -> One (optional text_codec)
        | City -> One (optional text_codec)
        | Country -> One (optional text_codec)
        | PostCode -> One (optional text_codec)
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
  Proof.Lists.map (fun (Any f) ->
      Error.{ field = Model.name f; reason = Missing })

let parse_complete fields =
  Result.bind (parse fields) (fun a -> complete a |> Result.map_error missing)

let parse_optional fields =
  Result.bind (parse fields) (fun a ->
      Domain.Address.all_or_nothing a |> Result.map_error missing)

let encode_optional a =
  Option.fold
    ~none:(List.map (fun n -> (n, "")) Model.names)
    ~some:Model.encode a

let decode = strict Model.names parse_optional
