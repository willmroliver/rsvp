open Port
open Domain
open Lwt_result.Syntax

type view = {
  untranslated : Localised.((id, Text.t) text) list;
  stale : Localised.((id, Text.t) text) list;
  translated : Localised.((id, Text.t) text) Encoding.Listing.page;
}

module Make
    (Context : Context)
    (S : sig
      module Texts : Stores.Texts with type db = Context.db
    end) =
struct
  open Context

  let list ctx ~by:(_ : User.admin) args =
    Lwt_result.map
      (fun texts ->
        let untranslated, stale, translated =
          List.fold_right
            (fun (t : (_, _) Localised.text) (untranslated, stale, translated)
               ->
              match Localised.status t.text with
              | Untranslated -> (t :: untranslated, stale, translated)
              | Stale -> (untranslated, t :: stale, translated)
              | Translated -> (untranslated, stale, t :: translated))
            texts ([], [], [])
        in
        {
          untranslated;
          stale;
          translated = Encoding.Listing.of_list args translated;
        })
      (S.Texts.list ~db:ctx.db)

  let get ctx ~by:(_ : User.admin) id = S.Texts.get ~db:ctx.db id
  let use ctx ~by:(_ : User.admin) id = S.Texts.use ~db:ctx.db id

  let update ctx ~by:(_ : User.admin) id translations =
    let* t = S.Texts.get ~db:ctx.db id in
    S.Texts.update ~db:ctx.db
      {
        t with
        text =
          List.fold_left
            (fun text (language, translation) ->
              Localised.translate language translation text)
            t.text translations;
      }
end
