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

let code notice email (ctx : Common.Context.t) =
  let l = ctx.lang in
  let address = D.Contact.email_to_string email in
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
                  (l.sign_in.sent ~email:address
                     ~minutes:(string_of_int (D.Code.lifetime / 60)));
              ];
            Forms.form ~csrf:ctx.csrf
              ~action:(Path.link Path.auth_code ())
              ~submit:[ txt l.sign_in.title ]
              [
                Forms.hidden (Wire.Auth.address, address);
                Widget.render ~words:l.words ~name:Wire.Auth.code
                  ~label:l.sign_in.code
                  ~encode:(fun s -> [ s ])
                  (Input { kind = Code; placeholder = "" })
                  Entry.blank;
              ];
            Forms.link (Path.link Path.auth_email ()) [ txt l.sign_in.again ];
          ];
      ])
