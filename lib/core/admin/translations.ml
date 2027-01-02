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

  let list ctx ~access:(_ : User.admin) args =
    let db = ctx.db in
    let* untranslated = S.Texts.of_status ~db Untranslated in
    let* stale = S.Texts.of_status ~db Stale in
    let+ translated = S.Texts.list ~db Translated args in
    { untranslated; stale; translated }

  let get ctx ~access:(_ : User.admin) id = S.Texts.get ~db:ctx.db id
  let use ctx ~access:(_ : User.admin) id = S.Texts.use ~db:ctx.db id

  let update ctx ~access:(_ : User.admin) id translations =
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
