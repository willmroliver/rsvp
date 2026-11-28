open Tyxml.Html

let view ?a ?(actions = []) ?(submit = "Save") ~csrf ~action entry inputs =
  Forms.form ~csrf ?a ~action ~actions
    ~submit:[ txt submit ]
    (Entry.problems entry @ [ Stack.view inputs ])
