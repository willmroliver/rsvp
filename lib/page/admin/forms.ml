open Tyxml.Html
open Platform.Ui
module D = Domain
module Entry = Platform.Ui.Entry
module Name = Wire.Form.Question.Name
module Kind = Wire.Form.Question.Kind

type key = Renaming | Asking | Revising of D.Form.Question.id
type focus = key Platform.Ui.Panel.focus

let list (forms : Core.Admin.forms) ctx =
  Layout.admin ~title:"Forms" ctx
    [
      p
        [
          txt
            "Forms hold the questions guests answer. Add a form from an \
             event's page; the questions in “About you” appear on every \
             guest's details.";
        ];
      Table.view ~empty:"No forms yet"
        ~headers:[ "Form"; "Shown on"; "Questions" ]
        ~row:(fun (event, (f : _ D.Form.t)) ->
          [
            [
              Forms.link
                (Path.link Path.admin_form f.id)
                [ txt (D.Text.to_string f.title) ];
            ];
            [ Record.Form.shown_on event ];
            [ txt (string_of_int (List.length f.questions)) ];
          ])
        forms;
    ]

let describe (D.Form.Question.Question q) =
  let options = List.map D.Text.to_string (D.Form.Question.options q.kind) in
  Record.Question.kind (Kind.tag q.kind)
  ^ match options with [] -> "" | os -> ": " ^ String.concat " · " os

let drops = function
  | [] -> None
  | lost -> Some ("Drops " ^ Record.Question.answers (List.length lost))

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
        strong [ txt (D.Text.to_string q.prompt) ];
        br ();
        small
          ~a:[ Css.cls Css.forms_description ]
          [
            span [ txt (describe question) ];
            span [ txt ("— " ^ Record.Question.answers (List.length given)) ];
          ];
      ]
  in
  let arrows =
    List.map (mover ctx q.id)
      [
        (D.Form.Up, Icon.ChevronUp, "Move up", not first);
        (Down, Icon.ChevronDown, "Move down", not last);
      ]
  in
  Platform.Ui.Panel.view ~id:("question-" ^ id) ~shown
    ~locked:(Option.is_some q.builtin)
    ~controls:[ div ~a:[ Css.cls Css.forms_movers ] arrows ]
    ~delete:
      (Platform.Ui.Delete.make ?impact:(drops given) ~id:("question-" ^ id)
         (Path.link Path.admin_question_delete q.id))
    ~a:[ Css.cls Css.forms_question ]
    ~action:(Path.link Path.admin_question q.id)
    ~key:(Revising q.id) ~focus
    (Platform.Ui.Section.map Wire.Form.Question.draft Record.Question.section)
    question ~csrf:ctx.csrf

let view focus ({ form = f; event; answers } : Core.Admin.form)
    (ctx : Common.Context.t) =
  let locked = Option.is_some f.builtin in
  Layout.admin ~title:(D.Text.to_string f.title)
    ~actions:
      (Forms.button_link
         (Path.with_query
            (Wire.Selection.encode
               { scope = Form f.id; question = None; option = None })
            (Path.link Path.admin_answers ()))
         [ txt "Answers" ]
      ::
      (match f.builtin with
      | None ->
          [
            Platform.Ui.Delete.standalone ~label:"Delete form"
              (Platform.Ui.Delete.make ?impact:(drops answers) ~id:"form"
                 (Path.link Path.admin_form_delete f.id))
              ~csrf:ctx.csrf;
          ]
      | Some _ -> []))
    ctx
    [
      Card.view
        [
          Platform.Ui.Panel.view ~id:"form" ~locked
            ~shown:
              (Details.rich
                 [
                   ("Title", [ txt (D.Text.to_string f.title) ]);
                   ("Shown on", [ Record.Form.shown_on event ]);
                 ])
            ~action:(Path.link Path.admin_form f.id)
            ~key:Renaming ~focus Record.Form.section f ~csrf:ctx.csrf;
        ];
      Card.view
        ([ h2 [ txt "Questions" ] ]
        @ (match f.questions with
          | [] -> [ p [ txt "No questions yet." ] ]
          | qs ->
              let last = List.length qs - 1 in
              List.mapi
                (fun n ->
                  question focus ctx answers ~first:(n = 0) ~last:(n = last))
                qs)
        @ [
            hr ();
            h3 [ txt "Ask a question" ];
            (let entry = Platform.Ui.Panel.entry Asking focus in
             Platform.Ui.Editor.view ~submit:"Add question"
               ~a:[ Css.cls Css.forms_question ]
               ~action:(Path.link Path.admin_form_questions f.id)
               entry
               (Record.Question.inputs ~scope:"ask" entry)
               ~csrf:ctx.csrf);
          ]);
    ]

let lossy form (lost : (D.User.id D.User.t * D.Text.t list) list)
    (D.Form.Question.Question q as question) (ctx : Common.Context.t) =
  Layout.admin ~title:"Confirm change" ctx
    [
      Card.view
        [
          Notice.view Warning
            (Printf.sprintf
               "This change to “%s” drops %s that no longer fit the question."
               (D.Text.to_string q.prompt)
               (Record.Question.answers (List.length lost)));
          Table.view ~empty:""
            ~headers:[ "Guest"; "Answer being dropped" ]
            ~row:(fun ((g : _ D.User.t), values) ->
              [
                [ txt (D.User.full_name g) ];
                [ txt (String.concat ", " (List.map D.Text.to_string values)) ];
              ])
            lost;
          Forms.form ~csrf:ctx.csrf
            ~action:(Path.link Path.admin_question q.id)
            ~actions:
              [
                Forms.button_link
                  (Path.link Path.admin_form form)
                  [ txt "Cancel" ];
              ]
            ~submit:[ txt "Save and drop answers" ]
            (List.map Forms.hidden
               ((Wire.Form.Question.confirm, "yes")
               :: Wire.Form.Question.encode question));
        ];
    ]
