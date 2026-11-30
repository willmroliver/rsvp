open Tyxml.Html
open Platform.Ui
module D = Domain
module Entry = Platform.Ui.Entry
module W = Wire.Event
module Lists = Platform.Proof.Lists
module Error = Platform.Encoding.Error

let style = Css.responses

let user l (v : Core.Responses.view) state (e : _ D.Event.t) (g : _ D.User.t) =
  div
    ~a:[ a_user_data "user" "" ]
    [
      Part.Response.choice l
        ~label:
          (match v.users with
          | { tail = []; _ } -> l.rsvp.join
          | _ -> D.User.full_name g)
        state g.id e;
      div
        ~a:[ a_user_data "questions" "" ]
        (Part.Question.inputs l state g.id e.forms);
    ]

let event l maps (v : Core.Responses.view) state
    (rows : D.Event.user Lists.non_empty) =
  section
    ([ header (Part.Event.view l maps rows.head.event) ]
    @ List.map
        (fun (r : D.Event.user) -> user l v state r.event r.user)
        (Lists.to_list rows))

let view maps (v : Core.Responses.view) state (ctx : Common.Context.t) =
  Layout.page ~title:ctx.lang.nav.rsvp ctx
    [
      Card.view
        (match v.events with
        | [] -> [ p [ txt ctx.lang.rsvp.pending ] ]
        | events ->
            (match D.Event.replied (List.concat_map Lists.to_list events) with
              | [] -> []
              | _ :: _ -> [ p [ small [ txt ctx.lang.rsvp.replied ] ] ])
            @ [
                Forms.form ~csrf:ctx.csrf
                  ~action:(Path.link Path.responses ())
                  ~submit:[ txt ctx.lang.rsvp.send ]
                  (Entry.problems ctx.lang.words state
                  @ [
                      Forms.hidden
                        (W.version_name, Entry.value state W.version_name);
                      div
                        ~a:[ Css.cls style ]
                        (List.concat_map
                           (fun rows ->
                             [
                               event ctx.lang maps v state rows;
                               Ornament.view ();
                             ])
                           events);
                    ]);
              ]);
    ]
