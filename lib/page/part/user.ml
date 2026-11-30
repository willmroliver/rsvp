open Tyxml.Html
open Platform.Ui
module D = Domain

let anchor (g : _ D.User.t) = "user-" ^ string_of_int (D.User.id_to_int g.id)

let card ?delete ?controls ~key ~focus ~action (ctx : Common.Context.t)
    questions ((g : _ D.User.t), answers) =
  let id = anchor g in
  Card.view
    ~a:[ a_id id ]
    [
      Panel.view ~words:ctx.lang.words ~id
        ~title:(h3 [ txt (D.User.full_name g) ])
        ?delete ?controls ~key ~focus ~action
        Platform.Ui.Section.(
          Record.User.section ctx.lang
          ++ Question.section ctx.lang questions answers)
        g ~csrf:ctx.csrf;
    ]
