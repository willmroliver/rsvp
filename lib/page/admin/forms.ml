open Tyxml.Html
open Platform.Ui
module D = Domain
module Entry = Platform.Ui.Entry
module Name = Wire.Form.Question.Name
module Kind = Wire.Form.Question.Kind

type key = Renaming | Asking | Revising of D.Form.Question.id
type focus = key Platform.Ui.Panel.focus

let list (forms : Core.Admin.forms) (ctx : Common.Context.t) =
  Layout.admin ~title:ctx.lang.nav.forms ctx
    [
      p [ txt (ctx.lang.forms.intro ~title:ctx.lang.profile.title) ];
      Table.view ~empty:ctx.lang.forms.empty
        ~headers:
          [
            ctx.lang.forms.form;
            ctx.lang.forms.shown_on;
            ctx.lang.forms.questions;
          ]
        ~row:(fun (event, (f : _ D.Form.t)) ->
          [
            [
              Forms.link
                (Path.link Path.admin_form f.id)
                [
                  txt
                    (D.Text.to_string
                       (D.Localised.get ctx.lang.language f.title));
                ];
            ];
            [ Record.Form.shown_on ctx.lang event ];
            [ txt (string_of_int (List.length f.questions)) ];
          ])
        forms;
    ]

let describe (l : Lang.t) (D.Form.Question.Question q) =
  let labels =
    List.map
      (fun (c : _ D.Form.Choice.t) ->
        D.Text.to_string (D.Localised.get l.language c.label))
      (D.Form.Question.choices q.kind)
  in
  Record.Question.kind l (Kind.tag q.kind)
  ^ match labels with [] -> "" | ls -> ": " ^ String.concat " · " ls

let drops (l : Lang.t) = function
  | [] -> None
  | lost ->
      Some
        (l.forms.drops ~answers:(Record.Question.answers l (List.length lost)))

let mover (ctx : Common.Context.t) q (direction, icon, label, available) =
  Forms.button_form ~csrf:ctx.csrf
    ~action:(Path.link Path.admin_question_move q)
    ~fields:
      [ (Wire.Form.direction, Wire.Form.direction_codec.encode direction) ]
    ~a:
      ([ a_class [ "quiet" ]; a_aria "label" [ label ] ]
      @ if available then [] else [ a_disabled () ])
    [ Icon.view icon ]

let question focus (ctx : Common.Context.t) answers ~first ~last
    (D.Form.Question.Question q as question) =
  let id = string_of_int (D.Form.Question.id_to_int q.id) in
  let given = D.Form.Answer.to_question question answers in
  let shown =
    div
      [
        strong
          [
            txt (D.Text.to_string (D.Localised.get ctx.lang.language q.prompt));
          ];
        br ();
        small
          ~a:[ Css.cls Css.forms_description ]
          [
            span [ txt (describe ctx.lang question) ];
            span
              [
                txt ("— " ^ Record.Question.answers ctx.lang (List.length given));
              ];
          ];
      ]
  in
  let arrows =
    List.map (mover ctx q.id)
      [
        (D.Form.Up, Icon.ChevronUp, ctx.lang.forms.move_up, not first);
        (Down, Icon.ChevronDown, ctx.lang.forms.move_down, not last);
      ]
  in
  Platform.Ui.Panel.view ~words:ctx.lang.words ~id:("question-" ^ id) ~shown
    ~locked:(Option.is_some q.builtin)
    ~controls:[ div ~a:[ Css.cls Css.forms_movers ] arrows ]
    ~delete:
      (Platform.Ui.Delete.make ?impact:(drops ctx.lang given)
         ~id:("question-" ^ id)
         (Path.link Path.admin_question_delete q.id))
    ~a:[ Css.cls Css.forms_question ]
    ~action:(Path.link Path.admin_question q.id)
    ~key:(Revising q.id) ~focus
    (Platform.Ui.Section.map
       (Wire.Form.Question.draft ctx.lang.language)
       (Record.Question.section ctx.lang))
    question ~csrf:ctx.csrf

let view focus ({ form = f; event; answers } : Core.Admin.form)
    (ctx : Common.Context.t) =
  let locked = Option.is_some f.builtin in
  let title = D.Text.to_string (D.Localised.get ctx.lang.language f.title) in
  Layout.admin ~title
    ~actions:
      (Forms.button_link
         (Path.with_query
            (Wire.Selection.encode
               { scope = Form f.id; question = None; option = None })
            (Path.link Path.admin_answers ()))
         [ txt ctx.lang.forms.answers ]
      ::
      (match f.builtin with
      | None ->
          [
            Platform.Ui.Delete.standalone ~label:ctx.lang.forms.delete
              (Platform.Ui.Delete.make ?impact:(drops ctx.lang answers)
                 ~id:"form"
                 (Path.link Path.admin_form_delete f.id))
              ~csrf:ctx.csrf;
          ]
      | Some _ -> []))
    ctx
    [
      Card.view
        [
          Platform.Ui.Panel.view ~words:ctx.lang.words ~id:"form" ~locked
            ~shown:
              (Details.rich
                 [
                   (ctx.lang.form.title, [ txt title ]);
                   ( ctx.lang.forms.shown_on,
                     [ Record.Form.shown_on ctx.lang event ] );
                 ])
            ~action:(Path.link Path.admin_form f.id)
            ~key:Renaming ~focus
            (Record.Form.section ctx.lang)
            (ctx.lang.language, f) ~csrf:ctx.csrf;
        ];
      Card.view
        ([ h2 [ txt ctx.lang.forms.questions ] ]
        @ (match f.questions with
          | [] -> [ p [ txt ctx.lang.forms.no_questions ] ]
          | qs ->
              let last = List.length qs - 1 in
              List.mapi
                (fun n ->
                  question focus ctx answers ~first:(n = 0) ~last:(n = last))
                qs)
        @ [
            hr ();
            h3 [ txt ctx.lang.forms.ask ];
            (let entry = Platform.Ui.Panel.entry Asking focus in
             Platform.Ui.Editor.view ~words:ctx.lang.words
               ~submit:ctx.lang.forms.add_question
               ~a:[ Css.cls Css.forms_question ]
               ~action:(Path.link Path.admin_form_questions f.id)
               entry
               (Record.Question.inputs ctx.lang ~scope:"ask" entry)
               ~csrf:ctx.csrf);
          ]);
    ]

let lossy form language (lost : (D.User.id D.User.t * D.Form.Answer.t) list)
    (D.Form.Question.Question q as question) (ctx : Common.Context.t) =
  Layout.admin ~title:ctx.lang.forms.confirm ctx
    [
      Card.view
        [
          Notice.view Warning
            (ctx.lang.forms.lossy
               ~prompt:
                 (D.Text.to_string (D.Localised.get ctx.lang.language q.prompt))
               ~answers:(Record.Question.answers ctx.lang (List.length lost)));
          Table.view ~empty:""
            ~headers:[ ctx.lang.table.guest; ctx.lang.forms.dropped ]
            ~row:(fun ((g : _ D.User.t), D.Form.Answer.Answer a) ->
              [
                [ txt (D.User.full_name g) ];
                [ txt (Part.Question.show ctx.lang a.kind a.value) ];
              ])
            lost;
          Forms.form ~csrf:ctx.csrf
            ~action:(Path.link Path.admin_question q.id)
            ~actions:
              [
                Forms.button_link
                  (Path.link Path.admin_form form)
                  [ txt ctx.lang.forms.cancel ];
              ]
            ~submit:[ txt ctx.lang.forms.save_dropping ]
            (List.map Forms.hidden
               ((Wire.Form.Question.confirm, "yes")
               :: (Wire.Localised.pin, Wire.Localised.language.encode language)
               :: Wire.Form.Question.encode language question));
        ];
    ]
