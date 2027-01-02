open Domain.Tag
open Encoding
open Field
open Field.GADT

let id_codec = Encoding.Codec.map Id.to_int Id.of_int int_codec
let tag = "tag"

module Model =
  Make
    (struct
      type 'id t = 'id Domain.Tag.t
      type 'a field = 'a Domain.Tag.field
      type any = Domain.Tag.any = Any : _ field -> any

      let all = all
      let get = get
    end)
    (struct
      let name : type a. a field -> string = function Name -> "name"
      let wire : type a. a field -> a wire = function Name -> One Text.codec
    end)

let encode = Model.encode

let decode =
  strict Model.names (fun fields ->
      let open Decode in
      let+ name = Model.field fields Name in
      ({ id = (); name } : draft t))

let held user = tag ^ "s-" ^ string_of_int (Domain.User.Id.to_int user)

let decode_held users =
  strict (List.map held users) (fun fields ->
      Decode.all
        (List.map
           (fun u ->
             Result.map
               (fun tags -> (u, tags))
               (values id_codec fields (held u)))
           users))
