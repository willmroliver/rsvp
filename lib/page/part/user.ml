open Tyxml.Html
open Platform.Ui

let anchor id = "user-" ^ string_of_int (Domain.User.Id.to_int id)

let card ?delete ?controls ?(fields = Domain.User.all) ~key ~focus ~action
    (ctx : Common.Context.t) questions ((g : Domain.User.t), answers) =
  let id = anchor g.id in
  let title = h3 [ txt (Domain.User.full_name g) ] in
  let shown =
    Details.view
      (Record.User.display ctx.lang g.profile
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
            ~values:
              (Wire.User.Model.encode g.profile
              @ Wire.Form.Answer.encode answers)
            shown
            (fun entry ->
              Editor.view ~words:ctx.lang.words ~csrf:ctx.csrf ~action ?delete
                entry
                (List.map
                   (fun (Domain.User.Any f) ->
                     Record.User.input ctx.lang ~scope:id entry f)
                   fields
                @ List.filter_map (Question.input ctx.lang entry g.id) questions
                )));
    ]
