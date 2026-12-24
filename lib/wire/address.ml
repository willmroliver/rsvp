open Domain.Address
open Encoding
open Decode
open Field
open Field.GADT

module Model =
  Make
    (struct
      type 'k t = Domain.Address.partial
      type 'a field = 'a Domain.Address.field
      type any = Domain.Address.any = Any : _ field -> any

      let all = Domain.Address.all
      let get = Domain.Address.get
    end)
    (struct
      let name : type a. a field -> string = function
        | Line1 -> "line_1"
        | Line2 -> "line_2"
        | City -> "city"
        | Country -> "country"
        | PostCode -> "post_code"

      let wire : type a. a field -> a wire = function
        | Line1 -> One (optional Text.codec)
        | Line2 -> One (optional Text.codec)
        | City -> One (optional Text.codec)
        | Country -> One (optional Text.codec)
        | PostCode -> One (optional Text.codec)
    end)

let parse fields =
  let+ line_1 = Model.field fields Line1
  and+ line_2 = Model.field fields Line2
  and+ city = Model.field fields City
  and+ country = Model.field fields Country
  and+ post_code = Model.field fields PostCode in
  ({ line_1; line_2; city; country; post_code } : partial)

let missing =
  Proof.Lists.map (fun (Any f) ->
      Error.{ field = Model.name f; reason = Missing })

let parse_complete fields =
  let* addr = parse fields in
  complete addr |> Result.map_error missing

let parse_optional fields =
  let* addr = parse fields in
  Domain.Address.all_or_nothing addr |> Result.map_error missing

let encode_optional a =
  Option.fold
    ~none:(List.map (fun n -> (n, "")) Model.names)
    ~some:(fun a -> Model.encode (partial a))
    a

let decode = strict Model.names parse_optional
