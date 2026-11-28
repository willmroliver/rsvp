open Tyxml.Html
open Platform.Ui
module D = Domain

let anchor (g : _ D.User.user) = "user-" ^ string_of_int (D.User.id_to_int g.id)

let card ?delete ~key ~focus ~action (ctx : Common.Context.t)
    (p : Core.Admin.profile) (g : _ D.User.user) =
  let id = anchor g in
  Card.view
    ~a:[ a_id id ]
    [
      Panel.view ~id
        ~title:(h3 [ txt (D.User.full_name g) ])
        ?delete ~key ~focus ~action
        Platform.Ui.Section.(
          Record.User.section ++ Question.section p.questions p.answers)
        g ~csrf:ctx.csrf;
    ]
