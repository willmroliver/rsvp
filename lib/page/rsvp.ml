open Tyxml.Html
open Platform.Ui
module D = Domain
module Entry = Platform.Ui.Entry
module W = Wire.Rsvp
module Error = Platform.Encoding.Error

let style = Css.rsvp

let replies =
  [ (D.Rsvp.Coming, "Joyfully accepts"); (NotComing, "Regretfully declines") ]

let reply ~label state user (e : _ D.Event.event) =
  Platform.Ui.Widget.render ~name:(W.status_name user e.id) ~label
    ~encode:(fun s -> [ W.status_codec.encode s ])
    (Choice replies) state

let user (v : Core.Rsvp.view) state (e : _ D.Event.event) (g : _ D.User.user) =
  div
    ~a:[ a_user_data "user" "" ]
    [
      reply
        ~label:
          (if D.Household.solo v.household then "Will you be joining us?"
           else D.User.full_name g)
        state g.id e;
      div
        ~a:[ a_user_data "questions" "" ]
        (Part.Question.inputs state g.id (D.Form.owned (Event e.id) v.forms));
    ]

let event v state (e : D.Event.id D.Event.event) =
  section
    ([ header (Part.Event.view e) ]
    @ List.map (user v state e) (Platform.Proof.Lists.to_list v.household.users)
    )

let view (v : Core.Rsvp.view) state (ctx : Common.Context.t) =
  Layout.page ~title:"RSVP" ctx
    [
      Card.view
        (match v.household.invited with
        | [] ->
            [
              p
                [
                  txt
                    "We're still putting the finishing touches to the \
                     invitations. Please check back soon.";
                ];
            ]
        | _ ->
            (if v.responses = [] then []
             else
               [
                 p
                   [
                     small
                       [
                         txt
                           "You've already replied. Change anything below and \
                            send it again.";
                       ];
                   ];
               ])
            @ [
                Forms.form ~csrf:ctx.csrf ~action:(Path.link Path.rsvp ())
                  ~submit:[ txt "Send" ]
                  (Entry.problems state
                  @ [
                      Forms.hidden
                        (W.version_name, Entry.value state W.version_name);
                      div
                        ~a:[ Css.cls style ]
                        (List.concat_map
                           (fun e -> [ event v state e; Ornament.view () ])
                           v.events);
                    ]);
              ]);
    ]
