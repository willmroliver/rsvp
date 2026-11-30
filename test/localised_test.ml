open Harness
open Rsvp.Domain
module G = QCheck2.Gen

let edit = G.triple Gen.localised Gen.language Gen.text

let suite =
  suite "Domain.Localised"
    [
      property "an edit reads back in its own language" edit (fun (t, l, x) ->
          Localised.get l (Localised.update l x t) = x);
      property "an edit leaves every other language stale" edit
        (fun (t, l, x) ->
          let edited = Localised.update l x t in
          Localised.get l t = x
          || fst edited.source = l
             && List.for_all
                  (fun (_, (found : _ Localised.translation)) -> found.stale)
                  edited.translations);
      property "translating never changes the source" edit (fun (t, l, x) ->
          (Localised.translate l x t).source = t.source);
      property "a translation fills its language, current" edit
        (fun (t, l, x) ->
          let translated = Localised.translate l x t in
          l = fst t.source
          || List.assoc_opt l translated.translations
             = Some { Localised.text = x; stale = false });
      property "a text is translated when every other language is current"
        Gen.localised (fun t ->
          Localised.status t = Translated
          = List.for_all
              (fun l ->
                l = fst t.source
                || List.exists
                     (fun (l', (found : _ Localised.translation)) ->
                       l' = l && not found.stale)
                     t.translations)
              Rsvp.Language.all);
      property "a stored text reads back unchanged" Gen.localised (fun t ->
          Localised.stored (fst t.source)
            ((fst t.source, { Localised.text = snd t.source; stale = false })
            :: t.translations)
          = Some t);
    ]
