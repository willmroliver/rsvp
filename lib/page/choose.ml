open Tyxml.Html
open Platform.Ui
module D = Domain

let person mode (ctx : Common.Context.t) ((u : _ D.User.t), replied) =
  Forms.button_form ~csrf:ctx.csrf
    ~action:
      (match (mode : Welcome.mode) with
      | Live -> Path.link Path.choose ()
      | Preview -> Path.link Path.admin_preview_person ())
    ~fields:[ (Wire.Auth.user, Wire.User.id_codec.encode u.id) ]
    [
      txt (D.User.full_name u);
      small
        [
          txt
            (match replied with
            | [] -> ctx.lang.reply.waiting
            | _ :: _ -> ctx.lang.reply.given);
        ];
    ]

let view mode arrival people (ctx : Common.Context.t) =
  Welcome.page ~title:ctx.lang.choose.title mode arrival ctx
    [
      p [ txt ctx.lang.choose.prompt ];
      div
        ~a:[ a_user_data "people" "" ]
        (List.map (person mode ctx) (Platform.Proof.Lists.to_list people));
    ]
