module Id = Proof.Ints.Id ()

type id = Id.t
type 'a translation = { text : 'a; stale : bool }

type 'a t = {
  source : Language.t * 'a;
  translations : (Language.t * 'a translation) list;
}

let make language text = { source = (language, text); translations = [] }

let get language t =
  Option.fold ~none:(snd t.source)
    ~some:(fun found -> found.text)
    (List.assoc_opt language t.translations)

let update language text t =
  if get language t = text then t
  else
    {
      source = (language, text);
      translations =
        List.remove_assoc language
          ((fst t.source, { text = snd t.source; stale = true })
          :: List.map
               (fun (l, found) -> (l, { found with stale = true }))
               t.translations);
    }

let translate language text t =
  if language = fst t.source then t
  else
    {
      t with
      translations =
        (language, { text; stale = false })
        :: List.remove_assoc language t.translations;
    }

type status = Untranslated | Stale | Translated

let statuses = [ Untranslated; Stale; Translated ]

let status t =
  List.fold_left
    (fun status language ->
      match (status, List.assoc_opt language t.translations) with
      | Untranslated, _ -> Untranslated
      | _, Some { stale = true; _ } -> Stale
      | _, None when language <> fst t.source -> Untranslated
      | status, _ -> status)
    Translated Language.all

let stored language rows =
  Option.map
    (fun source ->
      {
        source = (language, source.text);
        translations = List.remove_assoc language rows;
      })
    (List.assoc_opt language rows)

type ('id, 'a) text = { id : 'id; text : 'a t }

type use =
  | Event_title
  | Event_description
  | Form_title
  | Question_prompt
  | Choice_label
  | Mail_subject
  | Mail_text
  | Album_title
  | Album_description
