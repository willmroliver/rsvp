open Tyxml.Html
open Platform.Ui
module D = Domain

let person (v : Core.Responses.view) (ctx : Common.Context.t) (u : _ D.User.t) =
  Forms.button_form ~csrf:ctx.csrf ~action:(Path.link Path.choose ())
    ~fields:[ (Wire.Auth.user, Wire.User.id_codec.encode u.id) ]
    [
      txt (D.User.full_name u);
      small
        [
          txt
            (match
               D.Event.replied
                 (List.filter
                    (fun (r : D.Event.user) -> r.user.id = u.id)
                    (List.concat_map Platform.Proof.Lists.to_list v.events))
             with
            | [] -> "Not replied yet"
            | _ :: _ -> "Replied");
        ];
    ]

let view (v : Core.Responses.view) ctx =
  Layout.page ~title:"Who are you?" ctx
    [
      Card.view
        [
          Stack.view
            (p [ txt "This invitation is for a few of you. Which one are you?" ]
            :: List.map (person v ctx) (Platform.Proof.Lists.to_list v.users));
        ];
    ]
