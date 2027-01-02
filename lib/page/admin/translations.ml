open Tyxml.Html
open Platform.Ui

let cell (ctx : Common.Context.t)
    ({ id; text = t } : Domain.((Localised.id, Text.t) Localised.text)) language
    =
  let source, written = t.source in
  match List.assoc_opt language t.translations with
  | _ when language = source ->
      [
        Forms.link
          (Path.link Path.admin_translation id)
          [ txt (Domain.Text.to_string written) ];
        txt " ";
        small [ txt ctx.lang.translations.source ];
      ]
  | Some { Domain.Localised.text; stale = false } ->
      [ txt (Domain.Text.to_string text) ]
  | Some { Domain.Localised.text; stale = true } ->
      [
        txt (Domain.Text.to_string text);
        txt " ";
        small [ txt ctx.lang.translations.out_of_date ];
      ]
  | None -> [ txt "—" ]

let table ctx ~empty texts =
  Table.view ~wrap:true ~empty
    ~headers:(List.map Language.name Language.all)
    ~row:(fun t -> List.map (cell ctx t) Language.all)
    texts

let view (v : Core.Admin.Translations.view) (ctx : Common.Context.t) =
  let l = ctx.lang in
  let named : Domain.Localised.status -> string * string = function
    | Untranslated ->
        ( l.translations.missing_translation,
          l.translations.nothing_missing_a_translation )
    | Stale ->
        ( l.translations.changed_since_translated,
          l.translations.nothing_changed_since_translated )
    | Translated ->
        (l.translations.translated, l.translations.nothing_translated_yet)
  in
  let listed status =
    Path.with_query
      (Wire.Localised.status_query status)
      (Path.link Path.admin_translations ())
  in
  Layout.admin ~title:ctx.lang.nav.translations ctx
    [
      p [ txt l.translations.intro ];
      Tabs.view ~label:l.nav.translations
        (List.map
           (fun status ->
             (fst (named status), listed status, status = v.status))
           Domain.Localised.statuses);
      table ctx ~empty:(snd (named v.status)) v.texts.items;
      Pager.view ~words:l.words
        ~keep:(Wire.Localised.status_query v.status)
        (Path.link Path.admin_translations ())
        v.texts;
    ]

type suggestions = Off | On of (Language.t * Domain.Text.t) list

let edit suggestions
    ({ id; text = t } : Domain.((Localised.id, Text.t) Localised.text))
    (ctx : Common.Context.t) =
  let source, written = t.source in
  let suggested = match suggestions with Off -> [] | On s -> s in
  let others =
    List.filter_map
      (fun language ->
        let name = Language.name language in
        match
          ( List.assoc_opt language suggested,
            List.assoc_opt language t.translations )
        with
        | _ when language = source -> None
        | Some text, _ ->
            Some
              ( language,
                ctx.lang.translations.language_suggested ~language:name,
                Some text )
        | None, Some { Domain.Localised.text; stale = true } ->
            Some
              ( language,
                ctx.lang.translations.language_out_of_date ~language:name,
                Some text )
        | None, Some { text; stale = false } -> Some (language, name, Some text)
        | None, None -> Some (language, name, None))
      Language.all
  in
  let entry =
    Entry.of_values
      (List.filter_map
         (fun (language, _, text) ->
           Option.map
             (fun text ->
               ( Wire.Localised.language_codec.encode language,
                 Domain.Text.to_string text ))
             text)
         others)
  in
  Layout.admin ~title:ctx.lang.translations.translate
    ~crumbs:
      [ (ctx.lang.nav.translations, Path.link Path.admin_translations ()) ]
    ~actions:
      (match (suggestions, Domain.Localised.status t) with
      | On _, (Untranslated | Stale) ->
          [
            Forms.button_form ~csrf:ctx.csrf
              ~action:(Path.link Path.admin_translation_suggest id)
              ~a:[ a_class [ Forms.Class.quiet ] ]
              [
                Icon.(view AutoFix);
                txt ctx.lang.translations.suggest_translation;
              ];
          ]
      | Off, _ | On _, Translated -> [])
    ctx
    [
      Card.view
        ((match suggested with
           | [] -> []
           | _ :: _ ->
               [ Notice.view Success ctx.lang.translations.check_suggestions ])
        @ [
            Forms.form ~csrf:ctx.csrf
              ~action:(Path.link Path.admin_translation id)
              ~submit:[ txt ctx.lang.words.save ]
              (Details.view
                 [ (Language.name source, Domain.Text.to_string written) ]
              :: List.map
                   (fun (language, label, _) ->
                     Widget.render ~words:ctx.lang.words
                       ~name:(Wire.Localised.language_codec.encode language)
                       ~label
                       ~encode:(fun t -> [ Domain.Text.to_string t ])
                       (Input { kind = Text; placeholder = "" })
                       entry)
                   others);
          ]);
    ]
