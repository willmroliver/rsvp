open Encoding

let id_codec =
  Codec.map Domain.Localised.Id.to_int Domain.Localised.Id.of_int
    Field.int_codec

let language_codec = Codec.enum ~all:Language.all Language.tag
let language = "language"

let pinned current fields =
  Result.map
    (fun l -> (l, List.remove_assoc language fields))
    (Field.one
       ~missing:(language_codec.encode current)
       language_codec fields language)

let status_codec =
  Codec.enum ~all:Domain.Localised.statuses (function
    | Domain.Localised.Untranslated -> "untranslated"
    | Stale -> "stale"
    | Translated -> "translated")

let status_query status =
  [ (Encoding.Listing.filter, status_codec.encode status) ]

let decode_query =
  Field.strict
    Encoding.Listing.[ filter; from; size ]
    (fun fields ->
      let open Decode in
      let+ status =
        Field.one
          ~missing:(status_codec.encode Untranslated)
          status_codec fields Encoding.Listing.filter
      and+ args = Encoding.Listing.read fields in
      (status, args))

let decode =
  Field.strict (List.map language_codec.encode Language.all) (fun fields ->
      Ok
        (List.filter_map
           (fun l ->
             let open Option.Syntax in
             let* given = List.assoc_opt (language_codec.encode l) fields in
             let+ text = Domain.Text.parse given in
             (l, text))
           Language.all))
