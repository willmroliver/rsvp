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
      Editable.view ~id ?controls
        ~title:(h3 [ txt (D.User.full_name g) ])
        ~editing:(Panel.editing key focus)
        ~values:(Wire.User.Model.encode g @ Wire.Form.Answer.encode answers)
        (Details.view
           (Record.User.display ctx.lang g
           @ Question.display ctx.lang questions answers g.id))
        (fun entry ->
          Editor.view ~words:ctx.lang.words ~csrf:ctx.csrf ~action ?delete entry
            (Record.User.inputs ctx.lang ~scope:id entry
            @ List.map (Question.input ctx.lang entry g.id) questions));
    ]
