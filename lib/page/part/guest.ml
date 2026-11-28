open Tyxml.Html
open Html
open Component
module D = Domain

let anchor (g : _ D.Guest.guest) =
  "guest-" ^ string_of_int (D.Guest.id_to_int g.id)

let card ?delete ~key ~focus ~action ctx (p : Core.Admin.profile)
    (g : _ D.Guest.guest) =
  let id = anchor g in
  Card.view
    ~a:[ a_id id ]
    [
      Panel.view ~id
        ~title:(h3 [ txt (D.Guest.full_name g) ])
        ?delete ~key ~focus ~action
        Common.Section.(
          Record.Guest.section ++ Question.section p.questions p.answers)
        g ctx;
    ]
