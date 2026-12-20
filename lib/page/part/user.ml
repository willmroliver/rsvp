open Tyxml.Html
open Platform.Ui
module D = Domain

let anchor id = "user-" ^ string_of_int (D.User.id_to_int id)

let card ?delete ?controls ~key ~focus ~action (ctx : Common.Context.t)
    questions ((g : _ D.User.t), answers) =
  let id = anchor g.id in
  Card.view
    ~a:[ a_id id ]
    [
      Editable.view ~id ?controls
        ~title:(h3 [ txt (D.User.full_name g) ])
        ~editing:(Panel.editing key focus)
        ~values:(Wire.User.Model.encode g @ Wire.Form.Answer.encode answers)
        (Details.view
           (Record.User.display ctx.lang g
           @ ( ctx.lang.user.sign_in,
               match g.sign_in with
               | Link -> ctx.lang.user.by_link
               | Email -> ctx.lang.user.by_email
               | Passkey -> ctx.lang.user.by_passkey )
             :: Question.display ctx.lang questions answers g.id))
        (fun entry ->
          Editor.view ~words:ctx.lang.words ~csrf:ctx.csrf ~action ?delete entry
            (Record.User.inputs ctx.lang ~scope:id entry
            @ List.map (Question.input ctx.lang entry g.id) questions));
    ]
