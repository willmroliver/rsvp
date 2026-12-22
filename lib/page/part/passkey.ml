open Tyxml.Html
open Platform.Ui
module D = Domain

let response = "response"

let form ~ceremony ~action ~challenge ~rp ~options ~prompt ~submit
    (ctx : Common.Context.t) =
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
        [ txt ctx.lang.passkey.browser_unsupported ];
      input
        ~a:[ a_input_type `Hidden; a_name response; a_user_data "response" "" ]
        ();
    ]

let create ~action ~challenge ~rp (user : _ D.User.t) =
  form ~ceremony:"create" ~action ~challenge ~rp
    ~options:
      [
        a_user_data "user" (Wire.User.id_codec.encode user.id);
        a_user_data "name" (D.User.full_name user);
      ]

let get ~action ~challenge ~rp credentials =
  form ~ceremony:"get" ~action ~challenge ~rp
    ~options:[ a_user_data "credentials" (String.concat " " credentials) ]
