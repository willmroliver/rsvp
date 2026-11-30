open Tyxml.Html
open Platform.Ui
open Platform.Ui

type kind =
  | Bad_request
  | Signed_out
  | Forbidden
  | Not_found
  | Conflict
  | Server_error

let text (l : Lang.t) = function
  | Bad_request -> (l.error.bad_request, l.error.bad_request_detail)
  | Signed_out -> (l.error.signed_out, l.error.signed_out_detail)
  | Forbidden -> (l.error.forbidden, l.error.forbidden_detail)
  | Not_found -> (l.error.not_found, l.error.not_found_detail)
  | Conflict -> (l.error.conflict, l.error.conflict_detail)
  | Server_error -> (l.error.server, l.error.server_detail)

let view kind (ctx : Common.Context.t) =
  let title, explanation = text ctx.lang kind in
  Layout.page ~title ctx
    (Card.view
       [
         Stack.view
           [
             p [ txt explanation ];
             Forms.button_link (Path.link Path.home ())
               [ Icon.(view HomeOutline); txt ctx.lang.nav.home ];
           ];
       ]
    ::
    (match kind with
    | Signed_out ->
        [
          Card.view
            [
              p [ txt ctx.lang.error.email_prompt ];
              Forms.form ~csrf:ctx.csrf
                ~action:(Path.link Path.auth_email ())
                ~submit:[ txt ctx.lang.error.email_link ]
                [ Record.User.input ctx.lang Entry.blank Domain.User.Email ];
            ];
        ]
    | Bad_request | Forbidden | Not_found | Conflict | Server_error -> []))
