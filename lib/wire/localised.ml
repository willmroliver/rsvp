open Platform.Encoding

let language = Codec.enum ~all:Language.all Language.tag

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
