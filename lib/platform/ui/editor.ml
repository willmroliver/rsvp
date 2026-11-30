open Tyxml.Html

let view ~(words : Words.t) ?a ?(submit = words.save) ?delete ~csrf ~action
    entry inputs =
  let form actions =
    Forms.form ~csrf ?a ~action ~actions
      ~submit:[ txt submit ]
      (Entry.problems words entry @ [ Stack.view inputs ])
  in
  match delete with
  | None -> form []
  | Some d ->
      let button, remove = Delete.detached ~words ~csrf d in
      div [ form [ button ]; remove ]
