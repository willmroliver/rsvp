open Tyxml.Html
open Platform.Ui
module D = Domain

let named language = (Lang.get language).this_language

let cell (ctx : Common.Context.t) id (t : D.Text.t D.Localised.t) language =
  let source, written = t.source in
  match List.assoc_opt language t.translations with
  | _ when language = source ->
      [
        Forms.link
          (Path.link Path.admin_translation id)
          [ txt (D.Text.to_string written) ];
        txt " ";
        small [ txt ctx.lang.translations.source ];
      ]
  | Some { D.Localised.text; stale = false } -> [ txt (D.Text.to_string text) ]
  | Some { D.Localised.text; stale = true } ->
      [
        txt (D.Text.to_string text);
        txt " ";
        small [ txt ctx.lang.translations.out_of_date ];
      ]
  | None -> [ txt "—" ]

let table ctx ~empty texts =
  Table.view ~empty
    ~headers:(List.map named Language.all)
    ~row:(fun (id, t) -> List.map (cell ctx id t) Language.all)
    texts

let view (v : Core.Admin.translations) (ctx : Common.Context.t) =
  let group title = function
    | [] -> []
    | texts -> [ h2 [ txt title ]; table ctx ~empty:"" texts ]
  in
  Layout.admin ~title:ctx.lang.nav.translations ctx
    (p [ txt ctx.lang.translations.intro ]
     :: group ctx.lang.translations.untranslated v.untranslated
    @ group ctx.lang.translations.changed v.stale
    @ [
        h2 [ txt ctx.lang.translations.translated ];
        table ctx ~empty:ctx.lang.translations.nothing v.translated.items;
        Pager.view ~words:ctx.lang.words
          (Path.link Path.admin_translations ())
          v.translated;
      ])

let edit id (t : D.Text.t D.Localised.t) (ctx : Common.Context.t) =
  let source, written = t.source in
  let others =
    List.filter_map
      (fun language ->
        if language = source then None
        else Some (language, List.assoc_opt language t.translations))
      Language.all
  in
  let entry =
    Entry.of_values
      (List.filter_map
         (fun (language, found) ->
           Option.map
             (fun (f : _ D.Localised.translation) ->
               (Wire.Localised.language.encode language, D.Text.to_string f.text))
             found)
         others)
  in
  Layout.admin ~title:ctx.lang.translations.edit ctx
    [
      Card.view
        [
          Forms.form ~csrf:ctx.csrf
            ~action:(Path.link Path.admin_translation id)
            ~submit:[ txt ctx.lang.words.save ]
            (Details.view [ (named source, D.Text.to_string written) ]
            :: List.map
                 (fun (language, found) ->
                   Widget.render ~words:ctx.lang.words
                     ~name:(Wire.Localised.language.encode language)
                     ~label:
                       (match found with
                       | Some { D.Localised.stale = true; _ } ->
                           ctx.lang.translations.stale
                             ~language:(named language)
                       | _ -> named language)
                     ~encode:(fun t -> [ D.Text.to_string t ])
                     (Input { kind = Text; placeholder = "" })
                     entry)
                 others);
        ];
    ]
