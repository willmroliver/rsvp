open Tyxml.Html
open Html
open Component
module Entry = Common.Entry

type 'k focus = Viewing | Open of 'k * Entry.t

let editing key = function Open (k, e) when k = key -> Some e | _ -> None
let entry key focus = Option.value (editing key focus) ~default:Entry.blank

let view ?title ?shown ?controls ?a ?delete ?(locked = false) ~key ~focus ~id
    ~action (section : _ Common.Section.t) v ctx =
  let shown = Option.value shown ~default:(Details.view (section.display v)) in
  if locked then Editable.locked ?title ?controls shown
  else
    let editing = editing key focus in
    let entry =
      Option.value editing ~default:(Entry.of_values (section.prefill v))
    in
    let actions, after =
      match delete with
      | Some d ->
          let button, form = Delete.detached d ctx in
          ([ button ], [ form ])
      | None -> ([], [])
    in
    Editable.view ~id:("edit-" ^ id) ?title ?controls
      ~editing:(Option.is_some editing) shown
      (div
         (Editor.view ?a ~actions ~action entry
            (section.inputs v ~scope:id entry)
            ctx
         :: after))
