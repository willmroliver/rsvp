open Tyxml.Html
open Platform.Ui
module D = Domain

let response = "response"

let view ~rp ~challenge (user : D.User.id D.User.t) credentials
    (ctx : Common.Context.t) =
  let ceremony, action, prompt, submit, options =
    match credentials with
    | [] ->
        ( "create",
          Path.passkey,
          ctx.lang.passkey.register_prompt,
          ctx.lang.passkey.register,
          [
            a_user_data "user" (Wire.User.id_codec.encode user.id);
            a_user_data "name" (D.User.full_name user);
          ] )
    | credentials ->
        ( "get",
          Path.passkey_verify,
          ctx.lang.passkey.verify_prompt,
          ctx.lang.passkey.verify,
          [ a_user_data "credentials" (String.concat " " credentials) ] )
  in
  Layout.admin ~title:ctx.lang.passkey.title ctx
    [
      Card.view
        [
          Forms.form ~csrf:ctx.csrf ~action:(Path.link action ())
            ~a:
              (a_user_data "passkey" ceremony
              :: a_user_data "challenge" challenge
              :: a_user_data "rp" rp :: options)
            ~submit:[ txt submit ]
            [
              p [ txt prompt ];
              p
                ~a:[ a_hidden `Hidden; a_user_data "unsupported" "" ]
                [ txt ctx.lang.passkey.unsupported ];
              input
                ~a:
                  [
                    a_input_type `Hidden;
                    a_name response;
                    a_user_data "response" "";
                  ]
                ();
            ];
        ];
    ]
