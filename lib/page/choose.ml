open Tyxml.Html
open Platform.Ui
module D = Domain

let person (v : Core.Rsvp.view) (ctx : Common.Context.t) (u : _ D.User.user) =
  Forms.button_form ~csrf:ctx.csrf ~action:(Path.link Path.choose ())
    ~fields:[ (Wire.Auth.user, Wire.User.id_codec.encode u.id) ]
    [
      txt (D.User.full_name u);
      small
        [
          txt
            (if D.Rsvp.replied v.responses u.id then "Replied"
             else "Not replied yet");
        ];
    ]

let view (v : Core.Rsvp.view) ctx =
  Layout.page ~title:"Who are you?" ctx
    [
      Card.view
        [
          Stack.view
            (p [ txt "This invitation is for a few of you. Which one are you?" ]
            :: List.map (person v ctx)
                 (Platform.Proof.Lists.to_list v.household.users));
        ];
    ]
