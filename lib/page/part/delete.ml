open Tyxml.Html
open Html
open Component

type t = { id : string; action : Path.t; drops : int }

let make ?(drops = 0) ~id action = { id; action; drops }

let confirm t button =
  Confirm.view ~id:("delete-" ^ t.id)
    (Stack.view ~dir:Row ~gap:Small
       ((if t.drops = 0 then []
         else [ small [ txt ("Drops " ^ Record.Question.answers t.drops) ] ])
       @ [ button ]))

let standalone ~label t (ctx : Common.Context.t) =
  confirm t
    (Forms.button_form ~csrf:ctx.csrf ~action:t.action
       ~a:[ a_class [ "danger" ] ]
       [ txt label ])

let detached t (ctx : Common.Context.t) =
  let target = "remove-" ^ t.id in
  ( confirm t
      (Forms.submit_for target ~a:[ a_class [ "danger" ] ] [ txt "Delete" ]),
    Forms.post ~a:[ a_id target ] ~csrf:ctx.csrf ~action:t.action [] )
