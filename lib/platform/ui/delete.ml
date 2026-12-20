open Tyxml.Html

type t = { id : string; action : Http.Route.t; impact : string option }

let make ?impact ~id action = { id; action; impact }

let confirm ?impact ~id button =
  let id = "delete-" ^ id in
  Stack.view ~dir:Row ~gap:Small ~end_:true
    [
      Toggle.control ~id ~checked:false;
      Toggle.button
        ~classes:[ Forms.Class.danger; Forms.Class.quiet ]
        ~id
        [ Icon.(view TrashCanOutline) ]
        [ Icon.(view Close) ];
      Toggle.on
        [
          Stack.view ~dir:Row ~gap:Small
            (Option.fold ~none:[]
               ~some:(fun text -> [ small [ txt text ] ])
               impact
            @ [ button ]);
        ];
    ]

let standalone ~label ~csrf t =
  confirm ?impact:t.impact ~id:t.id
    (Forms.button_form ~csrf ~action:t.action
       ~a:[ a_class [ Forms.Class.danger ] ]
       [ Icon.(view TrashCanOutline); txt label ])

let detached ~(words : Words.t) ~csrf t =
  let target = "remove-" ^ t.id in
  ( confirm ?impact:t.impact ~id:t.id
      (Forms.submit_for target
         ~a:[ a_class [ Forms.Class.danger ] ]
         [ Icon.(view TrashCanOutline); txt words.delete ]),
    Forms.post ~a:[ a_id target ] ~csrf ~action:t.action [] )
