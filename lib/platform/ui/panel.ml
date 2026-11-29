open Tyxml.Html

type 'k focus = Viewing | Open of 'k * Entry.t

let editing key = function Open (k, e) when k = key -> Some e | _ -> None
let entry key focus = Option.value (editing key focus) ~default:Entry.blank

let view ~words ?title ?shown ?controls ?a ?delete ?(locked = false) ~key ~focus
    ~id ~csrf ~action (section : _ Section.t) v =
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
          let button, form = Delete.detached ~words ~csrf d in
          ([ button ], [ form ])
      | None -> ([], [])
    in
    Editable.view ~id:("edit-" ^ id) ?title ?controls
      ~editing:(Option.is_some editing) shown
      (div
         (Editor.view ~words ?a ~actions ~csrf ~action entry
            (section.inputs v ~scope:id entry)
         :: after))
