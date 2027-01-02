open Tyxml.Html
open Platform.Ui

let email ?passkey (ctx : Common.Context.t) =
  let l = ctx.lang in
  Layout.page ~title:l.sign_in.title ctx
    (Option.fold ~none:[]
       ~some:(fun (challenge, rp) ->
         [
           Card.view
             [
               Part.Passkey.get ~action:Path.passkey_sign_in ~challenge ~rp []
                 ~prompt:l.sign_in.saved_a_passkey_before
                 ~submit:l.sign_in.sign_in_with_passkey ctx;
             ];
         ])
       passkey
    @ [
        Card.view
          [
            p [ txt l.sign_in.well_email_a_code ];
            Forms.form ~csrf:ctx.csrf
              ~action:(Path.link Path.auth_email ())
              ~submit:[ txt l.sign_in.email_me_a_code ]
              [ Record.User.input l Entry.blank Domain.User.Email ];
          ];
      ])

let code ?notice ?(entry = Entry.blank) email (ctx : Common.Context.t) =
  let l = ctx.lang in
  Layout.page ~title:l.sign_in.enter_your_code ctx
    (Option.fold ~none:[]
       ~some:(fun say -> [ Notice.view Warning (say l) ])
       notice
    @ [
        Card.view
          [
            p
              [
                txt
                  (l.sign_in.email_with_code_sent
                     ~email:(Domain.Contact.email_to_string email)
                     ~minutes:Part.Code.minutes);
              ];
            Forms.form ~csrf:ctx.csrf
              ~action:(Path.link Path.auth_code ())
              ~submit:[ txt l.sign_in.title ]
              (Part.Code.inputs l email entry);
            Forms.link
              (Path.link Path.auth_email ())
              [ txt l.sign_in.send_a_new_code ];
          ];
      ])
