open Domain.Location
open Common
open Basic
open Basic.GADT

let id_codec = Tool.Codec.map id_to_int (fun v -> Id v) int_codec

module Model =
  Make
    (struct
      include Domain.Location

      type 'k t = 'k address
    end)
    (struct
      let name : type a. a field -> string = function
        | Line1 -> "line_1"
        | Line2 -> "line_2"
        | City -> "city"
        | Country -> "country"
        | PostCode -> "post_code"

      let wire : type a. a field -> a wire = function
        | Line1 -> One text_codec
        | Line2 -> One (optional text_codec)
        | City -> One (optional text_codec)
        | Country -> One (optional text_codec)
        | PostCode -> One text_codec
    end)

let decode fields =
  let open Decode in
  let+ () = Model.known fields
  and+ line_1 = Model.field fields Line1
  and+ line_2 = Model.field fields Line2
  and+ city = Model.field fields City
  and+ country = Model.field fields Country
  and+ post_code = Model.field fields PostCode in
  ({ id = (); line_1; line_2; city; country; post_code } : draft address)
