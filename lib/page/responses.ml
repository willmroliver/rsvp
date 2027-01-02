open Tyxml.Html
open Platform.Ui
module Lists = Proof.Lists

let style = Css.responses

let user l (v : Core.Responses.view) state (e : _ Domain.Event.t)
    (g : Domain.User.t) =
  div
    ~a:[ a_user_data "user" "" ]
    [
      Part.Response.choice l
        ~label:
          (match v.users with
          | { tail = []; _ } -> l.rsvp.will_you_be_joining
          | _ -> Domain.User.full_name g)
        state g.id e;
      div
        ~a:[ a_user_data "questions" "" ]
        (Part.Question.inputs l state g.id e.forms);
    ]

let event l maps (v : Core.Responses.view) state
    (event_users : Domain.Event.user Lists.non_empty) =
  section
    ([ header (Part.Event.view l maps event_users.head.event) ]
    @ List.map
        (fun (r : Domain.Event.user) -> user l v state r.event r.user)
        (Lists.to_list event_users))

let view (v : Core.Responses.view) state (ctx : Common.Context.t) =
  Layout.page ~title:ctx.lang.nav.rsvp ctx
    [
      Card.view
        (match v.by_event with
        | [] -> [ p [ txt ctx.lang.rsvp.finishing_touches ] ]
        | events ->
            (match Domain.Event.replied v.event_users with
              | [] -> []
              | _ :: _ -> [ p [ small [ txt ctx.lang.rsvp.already_replied ] ] ])
            @ [
                Forms.form ~csrf:ctx.csrf
                  ~action:(Path.link Path.responses ())
                  ~submit:[ txt ctx.lang.rsvp.send ]
                  (Entry.problems ctx.lang.words state
                  @ [
                      Forms.hidden
                        ( Wire.Event.version,
                          Entry.value state Wire.Event.version );
                      div
                        ~a:[ Css.cls style ]
                        (List.concat_map
                           (fun event_users ->
                             [
                               event ctx.lang ctx.maps v state event_users;
                               Ornament.view ();
                             ])
                           events);
                    ]);
              ]);
    ]
