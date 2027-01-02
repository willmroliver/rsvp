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
let selected = "selected"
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

let event = "event"
let tag = "tag"

let decode_invitation =
  strict [ event ] (fun fields -> one Event.id_codec fields event)

type query = {
  args : Listing.args;
  selection : Domain.Household.selection;
  selected : Domain.Household.id list;
  event : Domain.Event.id option;
  tag : Domain.Tag.id option;
}

let read fields =
  let open Decode in
  let+ args = Listing.read fields
  and+ selection =
    Field.one ~missing:"" selection_codec fields Listing.selection
  and+ selected = Field.values id_codec fields selected
  and+ event = Field.one ~missing:"" (optional Event.id_codec) fields event
  and+ tag = Field.one ~missing:"" (optional Tag.id_codec) fields tag in
  { args; selection; selected; event; tag }

let everyone =
  {
    args = Listing.default;
    selection = Domain.Household.Everyone;
    selected = [];
    event = None;
    tag = None;
  }

let encode_query q =
  Listing.encode q.args
  @ selection_query q.selection
  @ List.map (fun h -> (selected, id_codec.encode h)) q.selected
  @ Option.fold ~none:[]
      ~some:(fun e -> [ (event, Event.id_codec.encode e) ])
      q.event
  @ Option.fold ~none:[] ~some:(fun t -> [ (tag, Tag.id_codec.encode t) ]) q.tag

let names =
  [ selected; Listing.from; Listing.size; Listing.selection; event; tag ]

let decode_query = strict names read
let select = "select"

let select_codec : ([ `All | `None ], string, string) Codec.t =
  Codec.enum ~all:[ `All; `None ] (function `All -> "all" | `None -> "none")

let decode_select =
  strict (select :: names) (fun fields ->
      let open Decode in
      let+ query = read fields and+ extent = one select_codec fields select in
      (query, extent))

let decode_change key codec =
  strict (Field.back :: names) (fun fields ->
      let open Decode in
      let+ query = read fields
      and+ households =
        Result.bind (Field.values id_codec fields selected) (fun ids ->
            Option.to_result
              ~none:(Error.one selected Missing)
              (Proof.Lists.of_list ids))
      and+ target = Field.one codec fields key
      and+ back =
        Field.one ~missing:"" (optional Codec.identity) fields Field.back
      in
      ( { query with selected = []; event = None; tag = None },
        households,
        target,
        back ))
