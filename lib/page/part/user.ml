open Tyxml.Html
open Platform.Ui
module D = Domain

let anchor id = "user-" ^ string_of_int (D.User.id_to_int id)

let card ?delete ?controls ?(fields = D.User.all) ~key ~focus ~action
    (ctx : Common.Context.t) questions ((g : _ D.User.t), answers) =
  let id = anchor g.id in
  let title = h3 [ txt (D.User.full_name g) ] in
  let shown =
    Details.view
      (Record.User.display ctx.lang g
      @ ( ctx.lang.user.signs_in_with,
          match g.sign_in with
          | Link -> ctx.lang.user.by_link
          | Email -> ctx.lang.user.by_email
          | Passkey -> ctx.lang.user.by_passkey )
        :: Question.display ctx.lang questions answers g.id)
  in
  Card.view
    ~a:[ a_id id ]
    [
      (match fields with
      | [] -> Editable.locked ~title ?controls shown
      | _ :: _ ->
          Editable.view ~id ?controls ~title ~editing:(Panel.editing key focus)
            ~values:(Wire.User.Model.encode g @ Wire.Form.Answer.encode answers)
            shown
            (fun entry ->
              Editor.view ~words:ctx.lang.words ~csrf:ctx.csrf ~action ?delete
                entry
                (List.map
                   (fun (D.User.Any f) ->
                     Record.User.input ctx.lang ~scope:id entry f)
                   fields
                @ List.filter_map (Question.input ctx.lang entry g.id) questions
                )));
    ]
