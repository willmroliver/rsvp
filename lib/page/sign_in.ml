open Tyxml.Html
open Platform.Ui
module D = Domain

let email ?passkey (ctx : Common.Context.t) =
  let l = ctx.lang in
  Layout.page ~title:l.sign_in.title ctx
    (Option.fold ~none:[]
       ~some:(fun (challenge, rp) ->
         [
           Card.view
             [
               Part.Passkey.get ~action:Path.passkey_sign_in ~challenge ~rp []
                 ~prompt:l.sign_in.passkey_prompt ~submit:l.sign_in.passkey ctx;
             ];
         ])
       passkey
    @ [
        Card.view
          [
            p [ txt l.sign_in.prompt ];
            Forms.form ~csrf:ctx.csrf
              ~action:(Path.link Path.auth_email ())
              ~submit:[ txt l.sign_in.send ]
              [ Record.User.input l Entry.blank D.User.Email ];
          ];
      ])

let code ?notice email (ctx : Common.Context.t) =
  let l = ctx.lang in
  Layout.page ~title:l.sign_in.check ctx
    (Option.fold ~none:[]
       ~some:(fun say -> [ Notice.view Warning (say l) ])
       notice
    @ [
        Card.view
          [
            p
              [
                txt
                  (l.sign_in.sent
                     ~email:(D.Contact.email_to_string email)
                     ~minutes:Part.Code.minutes);
              ];
            Forms.form ~csrf:ctx.csrf
              ~action:(Path.link Path.auth_code ())
              ~submit:[ txt l.sign_in.title ]
              (Part.Code.inputs l email Entry.blank);
            Forms.link (Path.link Path.auth_email ()) [ txt l.sign_in.again ];
          ];
      ])
