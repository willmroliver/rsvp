open Tyxml.Html
open Platform.Ui
module D = Domain
module Entry = Platform.Ui.Entry
module W = Wire.Event
module Lists = Platform.Proof.Lists
module Error = Platform.Encoding.Error

let style = Css.responses

let user (v : Core.Responses.view) state (e : _ D.Event.t) (g : _ D.User.t) =
  div
    ~a:[ a_user_data "user" "" ]
    [
      Part.Response.choice
        ~label:
          (match v.users with
          | { tail = []; _ } -> "Will you be joining us?"
          | _ -> D.User.full_name g)
        state g.id e;
      div
        ~a:[ a_user_data "questions" "" ]
        (Part.Question.inputs state g.id e.forms);
    ]

let event (v : Core.Responses.view) state (rows : D.Event.user Lists.non_empty) =
  section
    ([ header (Part.Event.view rows.head.event) ]
    @ List.map
        (fun (r : D.Event.user) -> user v state r.event r.user)
        (Lists.to_list rows))

let view (v : Core.Responses.view) state (ctx : Common.Context.t) =
  Layout.page ~title:"RSVP" ctx
    [
      Card.view
        (match v.events with
        | [] ->
            [
              p
                [
                  txt
                    "We're still putting the finishing touches to the \
                     invitations. Please check back soon.";
                ];
            ]
        | events ->
            (match D.Event.replied (List.concat_map Lists.to_list events) with
              | [] -> []
              | _ :: _ ->
                  [
                    p
                      [
                        small
                          [
                            txt
                              "You've already replied. Change anything below \
                               and send it again.";
                          ];
                      ];
                  ])
            @ [
                Forms.form ~csrf:ctx.csrf ~action:(Path.link Path.responses ())
                  ~submit:[ txt "Send" ]
                  (Entry.problems state
                  @ [
                      Forms.hidden
                        (W.version_name, Entry.value state W.version_name);
                      div
                        ~a:[ Css.cls style ]
                        (List.concat_map
                           (fun rows ->
                             [ event v state rows; Ornament.view () ])
                           events);
                    ]);
              ]);
    ]
