open Tyxml.Html
open Platform.Ui
module D = Domain
module Lists = Platform.Proof.Lists

let text (ctx : Common.Context.t)
    (id, (t : D.Text.t D.Localised.t), (gaps : _ Lists.non_empty)) =
  let source, written = t.source in
  let entry =
    Entry.of_values
      (List.filter_map
         (fun (language, stale) ->
           Option.map
             (fun s ->
               (Wire.Localised.language.encode language, D.Text.to_string s))
             stale)
         (Lists.to_list gaps))
  in
  Card.view
    [
      Forms.form ~csrf:ctx.csrf
        ~action:(Path.link Path.admin_translation id)
        ~submit:[ txt ctx.lang.words.save ]
        (Details.view
           [ ((Lang.get source).this_language, D.Text.to_string written) ]
        :: List.map
             (fun (language, stale) ->
               let named = (Lang.get language).this_language in
               Widget.render ~words:ctx.lang.words
                 ~scope:("text-" ^ string_of_int (D.Localised.id_to_int id))
                 ~name:(Wire.Localised.language.encode language)
                 ~label:
                   (Option.fold ~none:named
                      ~some:(fun _ ->
                        ctx.lang.translations.stale ~language:named)
                      stale)
                 ~encode:(fun t -> [ D.Text.to_string t ])
                 (Input { kind = Text; placeholder = "" })
                 entry)
             (Lists.to_list gaps));
    ]

let view texts (ctx : Common.Context.t) =
  Layout.admin ~title:ctx.lang.nav.translations ctx
    (match texts with
    | [] -> [ p [ txt ctx.lang.translations.empty ] ]
    | texts ->
        p [ txt ctx.lang.translations.intro ] :: List.map (text ctx) texts)
