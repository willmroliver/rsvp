open Tyxml.Html
open Platform.Ui
module D = Domain

let card ((u : D.User.id D.User.t), _) body =
  Card.view (h3 [ txt (D.User.full_name u) ] :: body)

let view ((f : D.Form.id D.Form.t), answering, others) entry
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
      others
  in
  let mine, theirs =
    List.partition_map
      (fun (((u : _ D.User.t), _) as person) ->
        match ctx.user with
        | Some (me : _ D.User.t) when me.id = u.id -> Either.Left person
        | Some _ | None -> Right person)
      answering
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
            (match (mine, wrong) with
            | [], _ | _, true -> [ a_open () ]
            | _ -> [])
          (summary
             [
               Icon.view Pencil;
               txt
                 (match answers with
                 | [] -> l.answers.for_them ~name
                 | _ :: _ -> l.answers.change_theirs ~name);
             ])
          (inputs u);
      ]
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
                  card person (inputs u))
                mine
            @ List.map for_them theirs @ shown);
        ])
