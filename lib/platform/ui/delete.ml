open Tyxml.Html

type t = { id : string; action : Http.Route.t; impact : string option }

let make ?impact ~id action = { id; action; impact }

let confirm t button =
  Confirm.view ~id:("delete-" ^ t.id)
    (Stack.view ~dir:Row ~gap:Small
       (Option.fold ~none:[] ~some:(fun text -> [ small [ txt text ] ]) t.impact
       @ [ button ]))

let standalone ~label ~csrf t =
  confirm t
    (Forms.button_form ~csrf ~action:t.action
       ~a:[ a_class [ "danger" ] ]
       [ txt label ])

let detached ~csrf t =
  let target = "remove-" ^ t.id in
  ( confirm t
      (Forms.submit_for target ~a:[ a_class [ "danger" ] ] [ txt "Delete" ]),
    Forms.post ~a:[ a_id target ] ~csrf ~action:t.action [] )
