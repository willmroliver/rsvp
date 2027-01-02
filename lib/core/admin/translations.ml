open Port
open Domain
open Lwt_result.Syntax

type view = {
  status : Localised.status;
  texts : Localised.((id, Text.t) text) Encoding.Listing.page;
}

module Make
    (Context : Context)
    (S : sig
      module Texts : Stores.Texts with type db = Context.db
    end) =
struct
  open Context

  let list ctx ~access:(_ : User.admin) status args =
    let+ texts = S.Texts.list ~db:ctx.db status args in
    { status; texts }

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
