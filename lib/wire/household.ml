open Domain.Household
open Encoding
open Field
open Field.GADT

let id_codec = Encoding.Codec.map Id.to_int Id.of_int int_codec
let prefix = "household"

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

let decode_invitation =
  strict [ Event.prefix ] (fun fields -> one Event.id_codec fields Event.prefix)

let chosen = "households"
let uninvited = "uninvited"

let selection_codec =
  Codec.
    {
      encode =
        (function
        | Domain.Household.Everyone -> ""
        | Tagged t -> tag Tag.prefix (Domain.Tag.Id.to_int t)
        | Invited e -> tag Event.prefix (Domain.Event.Id.to_int e)
        | Uninvited e -> tag uninvited (Domain.Event.Id.to_int e));
      decode =
        (function
        | "" -> Ok Domain.Household.Everyone
        | v ->
            untag
              [
                ( Tag.prefix,
                  fun n -> Domain.Household.Tagged (Domain.Tag.Id.of_int n) );
                ( Event.prefix,
                  fun n -> Domain.Household.Invited (Domain.Event.Id.of_int n)
                );
                ( uninvited,
                  fun n -> Domain.Household.Uninvited (Domain.Event.Id.of_int n)
                );
              ]
              v);
    }

let selection_query = function
  | Domain.Household.Everyone -> []
  | s -> [ (Listing.selection, selection_codec.encode s) ]

type query = {
  args : Listing.args;
  selection : Domain.Household.selection;
  chosen : Domain.Household.id list;
}

let read fields =
  let open Decode in
  let+ args = Listing.read fields
  and+ selection =
    Field.one ~missing:"" selection_codec fields Listing.selection
  and+ chosen = Field.values id_codec fields chosen in
  { args; selection; chosen }

let everyone =
  { args = Listing.default; selection = Domain.Household.Everyone; chosen = [] }

let chosen_fields = List.map (fun h -> (chosen, id_codec.encode h))

let encode_query q =
  Listing.encode q.args @ selection_query q.selection @ chosen_fields q.chosen

let names = [ chosen; Listing.from; Listing.size; Listing.selection ]
let decode_query = strict names read

let decode_chosen key codec =
  strict (Event.prefix :: Tag.prefix :: names) (fun fields ->
      let open Decode in
      let+ query = read fields
      and+ households =
        Result.bind (Field.values id_codec fields chosen) (fun ids ->
            Option.to_result ~none:(Error.one chosen Missing)
              (Proof.Lists.of_list ids))
      and+ target = Field.one codec fields key in
      ({ query with chosen = [] }, households, target))
