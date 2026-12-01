open Tyxml.Html
open Platform.Ui
module D = Domain

let person (ctx : Common.Context.t) ((u : _ D.User.t), replied) =
  Forms.button_form ~csrf:ctx.csrf ~action:(Path.link Path.choose ())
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

let view people (ctx : Common.Context.t) =
  Layout.page ~title:ctx.lang.choose.title ctx
    [
      Card.view
        [
          Stack.view
            (p [ txt ctx.lang.choose.prompt ]
            :: List.map (person ctx) (Platform.Proof.Lists.to_list people));
        ];
    ]
