open Tyxml.Html

let view ~(words : Words.t) ?a ?(actions = []) ?(submit = words.save) ~csrf
    ~action entry inputs =
  Forms.form ~csrf ?a ~action ~actions
    ~submit:[ txt submit ]
    (Entry.problems words entry @ [ Stack.view inputs ])
