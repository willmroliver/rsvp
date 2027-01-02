open Tyxml.Html
open Platform.Ui

type key = Renaming | Asking | Revising of Domain.Form.Question.id
type focus = key Panel.focus

let list (forms : Core.Admin.Forms.item list) (ctx : Common.Context.t) =
  Layout.admin ~title:ctx.lang.nav.forms
    ~actions:
      [
        Forms.button_link
          (Path.link Path.admin_form_new ())
          [ Icon.(view Plus); txt ctx.lang.forms.new_form ];
      ]
    ctx
    [
      p [ txt (ctx.lang.forms.intro ~title:ctx.lang.profile.about_you) ];
      Table.view ~empty:ctx.lang.forms.no_forms_yet
        ~headers:
          [
            ctx.lang.forms.form;
            ctx.lang.forms.shown_on;
            ctx.lang.forms.questions;
          ]
        ~row:(fun (event, (f : _ Domain.Form.t)) ->
          [
            [
              Forms.link
                (Path.link Path.admin_form f.id)
                [ txt (Domain.Text.local ctx.lang.language f.title) ];
            ];
            [ Record.Form.shown_on ctx.lang event f ];
            [ txt (string_of_int (List.length f.questions)) ];
          ])
        forms;
    ]

let create entry (ctx : Common.Context.t) =
  Layout.admin ~title:ctx.lang.forms.new_form
    ~crumbs:[ (ctx.lang.nav.forms, Path.link Path.admin_forms ()) ]
    ctx
    [
      Card.view
        [
          Editor.view ~words:ctx.lang.words
            ~action:(Path.link Path.admin_forms ())
            entry
            (Record.Form.inputs ctx.lang entry)
            ~csrf:ctx.csrf;
        ];
    ]

let describe (l : Lang.t) (Domain.Form.Question.Question q) =
  let labels =
    List.map
      (fun (c : _ Domain.Form.Choice.t) -> Domain.Text.local l.language c.label)
      (Domain.Form.Question.choices q.kind)
  in
  Record.Question.kind l (Wire.Form.Question.Kind.tag q.kind)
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
      ([ a_class [ Forms.Class.quiet ]; a_aria "label" [ label ] ]
      @ if available then [] else [ a_disabled () ])
    [ Icon.view icon ]

let question focus (ctx : Common.Context.t) ~place answers ~first ~last
    (Domain.Form.Question.Question q as question) =
  let id = "question-" ^ string_of_int (Domain.Form.Question.Id.to_int q.id) in
  let given = Domain.Form.Answer.to_question question answers in
  let shown =
    div
      [
        strong [ txt (Domain.Text.local ctx.lang.language q.prompt) ];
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
  let controls =
    [
      div
        ~a:[ Css.cls Css.forms_movers ]
        (List.map (mover ctx q.id)
           [
             (Domain.Form.Up, Icon.ChevronUp, ctx.lang.words.move_up, not first);
             (Down, Icon.ChevronDown, ctx.lang.words.move_down, not last);
           ]);
    ]
  in
  match q.builtin with
  | Some _ -> Editable.locked ~controls shown
  | None ->
      Editable.view ~id ~controls ~editing:(Panel.editing (Revising q.id) focus)
        ~values:
          (Wire.Form.Question.encode ctx.lang.language
             ~key:Wire.Form.Question.choice_codec.encode question) shown
        (fun entry ->
          Editor.view ~words:ctx.lang.words ~csrf:ctx.csrf
            ~a:[ Css.cls Css.forms_question ]
            ~action:(Path.link Path.admin_question q.id)
            ~delete:
              (Delete.make ?impact:(drops ctx.lang given) ~id
                 (Path.link Path.admin_question_delete q.id))
            entry
            (Record.Question.inputs ctx.lang ~place ~scope:id entry
            @ [ Record.Question.options ctx.lang ~scope:id entry ]))

let view focus ({ form = f; event; answers } : Core.Admin.Forms.view)
    (ctx : Common.Context.t) =
  let title = Domain.Text.local ctx.lang.language f.title in
  Layout.admin ~title
    ~crumbs:[ (ctx.lang.nav.forms, Path.link Path.admin_forms ()) ]
    ~actions:
      (Forms.button_link
         (Path.with_query
            (Wire.Selection.encode
               { scope = Form f.id; question = None; option = None })
            (Path.link Path.admin_answers ()))
         [ Icon.(view ClipboardTextOutline); txt ctx.lang.forms.answers ]
      ::
      (match f.place with
      | Event _ | Alone ->
          [
            Delete.standalone ~label:ctx.lang.forms.delete_form
              (Delete.make ?impact:(drops ctx.lang answers) ~id:"form"
                 (Path.link Path.admin_form_delete f.id))
              ~csrf:ctx.csrf;
          ]
      | Builtin _ -> []))
    ctx
    [
      Card.view
        [
          (let shown =
             Details.rich
               [
                 (ctx.lang.form.title, [ txt title ]);
                 ( ctx.lang.forms.shown_on,
                   [ Record.Form.shown_on ctx.lang event f ] );
               ]
           in
           match f.place with
           | Builtin _ -> Editable.locked shown
           | Event _ | Alone ->
               Editable.view ~id:"form"
                 ~editing:(Panel.editing Renaming focus)
                 ~values:(Wire.Form.Model.encode (ctx.lang.language, f))
                 shown
                 (fun entry ->
                   Editor.view ~words:ctx.lang.words ~csrf:ctx.csrf
                     ~action:(Path.link Path.admin_form f.id)
                     entry
                     (Record.Form.inputs ctx.lang ~scope:"form" entry)));
        ];
      Card.view
        ([ h2 [ txt ctx.lang.forms.questions ] ]
        @ (match f.questions with
          | [] -> [ p [ txt ctx.lang.forms.no_questions ] ]
          | qs ->
              let last = List.length qs - 1 in
              List.mapi
                (fun n ->
                  question focus ctx ~place:f.place answers ~first:(n = 0)
                    ~last:(n = last))
                qs)
        @ [
            hr ();
            h3 [ txt ctx.lang.forms.ask_a_question ];
            (let entry = Panel.entry Asking focus in
             Editor.view ~words:ctx.lang.words
               ~submit:ctx.lang.forms.add_question
               ~a:[ Css.cls Css.forms_question ]
               ~action:(Path.link Path.admin_form_questions f.id)
               entry
               (Record.Question.inputs ctx.lang ~place:f.place ~scope:"ask"
                  entry
               @ [ Record.Question.options ctx.lang ~scope:"ask" entry ])
               ~csrf:ctx.csrf);
          ]);
    ]

let lossy form language (lost : (Domain.User.t * Domain.Form.Answer.t) list)
    (Domain.Form.Question.Question q as question) (ctx : Common.Context.t) =
  Layout.admin ~title:ctx.lang.forms.confirm_change
    ~crumbs:[ (ctx.lang.nav.forms, Path.link Path.admin_forms ()) ]
    ctx
    [
      Card.view
        [
          Notice.view Warning
            (ctx.lang.forms.change_drops_answers
               ~prompt:(Domain.Text.local ctx.lang.language q.prompt)
               ~answers:(Record.Question.answers ctx.lang (List.length lost)));
          Table.view ~empty:""
            ~headers:
              [ ctx.lang.table.guest; ctx.lang.forms.answer_being_dropped ]
            ~row:(fun ((g : Domain.User.t), Domain.Form.Answer.Answer a) ->
              [
                [ txt (Domain.User.full_name g) ];
                [ txt (Part.Question.show ctx.lang a.kind a.value) ];
              ])
            lost;
          Forms.form ~csrf:ctx.csrf
            ~action:(Path.link Path.admin_question q.id)
            ~actions:
              [
                Forms.button_link
                  (Path.link Path.admin_form form)
                  [ Icon.(view Close); txt ctx.lang.forms.cancel ];
              ]
            ~submit:[ txt ctx.lang.forms.save_and_drop_answers ]
            (List.map Forms.hidden
               ((Wire.Form.Question.confirm, "yes")
               :: ( Wire.Localised.language,
                    Wire.Localised.language_codec.encode language )
               :: Wire.Form.Question.encode language
                    ~key:
                      (Encoding.Field.optional Wire.Form.Question.choice_codec)
                        .encode question));
        ];
    ]
