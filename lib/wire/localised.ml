open Platform.Encoding

let id_codec =
  Codec.map Domain.Localised.id_to_int
    (fun v -> Domain.Localised.Id v)
    Field.int_codec

let language = Codec.enum ~all:Language.all Language.tag
let pin = "language"

let pinned current fields =
  Result.map
    (fun l -> (l, List.remove_assoc pin fields))
    (Field.one ~missing:(language.encode current) language fields pin)

let decode =
  Field.strict (List.map language.encode Language.all) (fun fields ->
      Ok
        (List.filter_map
           (fun l ->
             Option.map
               (fun text -> (l, text))
               (Option.bind
                  (List.assoc_opt (language.encode l) fields)
                  Domain.Text.parse))
           Language.all))
