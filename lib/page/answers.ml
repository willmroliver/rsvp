open Tyxml.Html
open Platform.Ui
module D = Domain

let card ((u : D.User.id D.User.t), _) body =
  Card.view (h3 [ txt (D.User.full_name u) ] :: body)

let view ({ form = f; yours; others; locked } : Core.Answers.view) entry
    (ctx : Common.Context.t) =
  let l = ctx.lang in
  let inputs (u : _ D.User.t) =
    List.map (Part.Question.input l entry u.id) f.questions
  in
  let shown =
    List.map
      (fun (((u : _ D.User.t), answers) as person) ->
        card person
          [ Details.view (Part.Question.display l f.questions answers u.id) ])
      locked
  in
  let for_them (((u : _ D.User.t), answers) as person) =
    let name = D.Text.to_string u.first_name in
    let wrong =
      List.exists
        (fun q ->
          Option.is_some
            (Entry.reason entry
               (Wire.Form.Answer.name u.id (D.Form.Question.id q))))
        f.questions
    in
    card person
      [
        details
          ~a:
            (match (yours, wrong) with
            | None, _ | _, true -> [ a_open () ]
            | Some _, false -> [])
          (summary
             [
               Icon.view Pencil;
               txt
                 (match answers with
                 | [] -> l.answers.answer_for_them_too ~name
                 | _ :: _ -> l.answers.change_their_answers ~name);
             ])
          (inputs u);
      ]
  in
  Layout.page
    ~title:(D.Text.local l.language f.title)
    ctx
    (match (yours, others) with
    | None, [] -> shown
    | Some _, _ | None, _ :: _ ->
        [
          Forms.form ~csrf:ctx.csrf
            ~action:(Path.link Path.answers f.id)
            ~submit:[ txt l.words.save ]
            (Entry.problems l.words entry
            @ List.map
                (fun (((u : _ D.User.t), _) as person) ->
                  card person (inputs u))
                (Option.to_list yours)
            @ List.map for_them others @ shown);
        ])
