open Tyxml.Html
open Platform.Ui
module D = Domain

let card ((u : D.User.id D.User.t), _) body =
  Card.view (h3 [ txt (D.User.full_name u) ] :: body)

let view ((f : D.Form.id D.Form.t), answering, others) entry
    (ctx : Common.Context.t) =
  let l = ctx.lang in
  let shown =
    List.map
      (fun (((u : _ D.User.t), answers) as person) ->
        card person
          [ Details.view (Part.Question.display l f.questions answers u.id) ])
      others
  in
  Layout.page
    ~title:(D.Text.local l.language f.title)
    ctx
    (match answering with
    | [] -> shown
    | _ :: _ ->
        [
          Forms.form ~csrf:ctx.csrf
            ~action:(Path.link Path.answers f.id)
            ~submit:[ txt l.words.save ]
            (Entry.problems l.words entry
            @ List.map
                (fun (((u : _ D.User.t), _) as person) ->
                  card person
                    (List.map (Part.Question.input l entry u.id) f.questions))
                answering
            @ shown);
        ])
