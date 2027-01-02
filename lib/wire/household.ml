open Domain.Household
open Encoding
open Field
open Field.GADT

let id_codec = Encoding.Codec.map Id.to_int Id.of_int int_codec
let tag = "household"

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
      let name : type a. a field -> string = function Name -> "name"

      let wire : type a. a field -> a wire = function
        | Name -> One (optional Text.codec)
    end)

let encode s = Model.encode s @ Address.encode_optional s.address

let parse fields =
  let open Decode in
  let+ name = Model.field fields Name
  and+ address = Address.parse_optional fields in
  { name; address }

let decode = strict (Model.names @ Address.Model.names) parse
let invited = "events"

let decode_invited =
  strict [ invited ] (fun fields -> values Event.id_codec fields invited)

let chosen = "households"

let decode_invitation =
  strict [ chosen; Event.tag; Listing.from; Listing.size ] (fun fields ->
      let open Decode in
      let+ households =
        Result.bind (Field.values id_codec fields chosen) (fun ids ->
            Option.to_result ~none:(Error.one chosen Missing)
              (Proof.Lists.of_list ids))
      and+ event = Field.one Event.id_codec fields Event.tag
      and+ args = Listing.read fields in
      (args, households, event))
