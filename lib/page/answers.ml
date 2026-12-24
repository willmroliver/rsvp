open Tyxml.Html
open Platform.Ui

let card ((u : Domain.User.(id t)), _) body =
  Card.view (h3 [ txt (Domain.User.full_name u) ] :: body)

let view ({ form = f; yours; others; locked; photos } : Core.Answers.view) entry
    (ctx : Common.Context.t) =
  let l = ctx.lang in
  let inputs ((u : _ Domain.User.t), answers) =
    List.filter_map
      (fun (Domain.Form.Question.Question q as question) ->
        match q.kind with
        | Photos ->
            let given =
              Option.fold ~none:[] ~some:Domain.Form.Answer.photos
                (Domain.Form.Answer.find u.id q.id answers)
            in
            Some
              (Part.Photo.answered ctx
                 ~label:(Domain.Text.local l.language q.prompt)
                 ~name:(Wire.Form.Answer.name u.id q.id)
                 (List.filter
                    (fun (p : _ Domain.Photo.t) -> List.mem p.id given)
                    photos))
        | One _ | Many _ | Free -> Part.Question.input l entry u.id question)
      f.questions
  in
  let shown =
    List.map
      (fun (((u : _ Domain.User.t), answers) as person) ->
        card person
          [ Details.view (Part.Question.display l f.questions answers u.id) ])
      locked
  in
  let for_them (((u : _ Domain.User.t), answers) as person) =
    let name = Domain.Text.to_string u.first_name in
    let wrong =
      List.exists
        (fun q ->
          Option.is_some
            (Entry.reason entry
               (Wire.Form.Answer.name u.id (Domain.Form.Question.id q))))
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
          (inputs person);
      ]
  in
  Layout.page
    ~title:(Domain.Text.local l.language f.title)
    ctx
    (match (yours, others) with
    | None, [] -> shown
    | Some _, _ | None, _ :: _ ->
        [
          Forms.form ~csrf:ctx.csrf
            ~a:[ a_enctype "multipart/form-data" ]
            ~action:(Path.link Path.answers f.id)
            ~submit:[ txt l.words.save ]
            (Entry.problems l.words entry
            @ List.map
                (fun person -> card person (inputs person))
                (Option.to_list yours)
            @ List.map for_them others @ shown);
        ])
