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
