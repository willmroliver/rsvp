open Tyxml.Html
open Html
open Component

let view ?a ?(actions = []) ?(submit = "Save") ~action entry inputs
    (ctx : Common.Context.t) =
  Forms.form ~csrf:ctx.csrf ?a ~action ~actions
    ~submit:[ txt submit ]
    (Common.Entry.problems entry @ [ Stack.view inputs ])
