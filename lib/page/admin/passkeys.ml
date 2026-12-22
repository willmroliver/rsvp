open Tyxml.Html
open Platform.Ui
module D = Domain

let view ~rp ~challenge (user : D.User.id D.User.t) credentials
    (ctx : Common.Context.t) =
  Layout.admin ~title:ctx.lang.passkey.title ctx
    [
      Card.view
        [
          (match credentials with
          | [] ->
              Part.Passkey.create ~action:Path.passkey ~challenge ~rp user
                ~prompt:ctx.lang.passkey.register_to_continue
                ~submit:ctx.lang.passkey.register_a_passkey ctx
          | credentials ->
              Part.Passkey.get ~action:Path.passkey_verify ~challenge ~rp
                credentials ~prompt:ctx.lang.passkey.confirm_its_you
                ~submit:ctx.lang.passkey.verify_with_passkey ctx);
        ];
    ]
