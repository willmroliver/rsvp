open Tyxml.Html
open Platform.Ui
module D = Domain
module A = Core.Admin
module Selection = Wire.Selection
module Ordinal = Selection.Ordinal

let link (selection : Selection.t) =
  Path.with_query (Selection.encode selection) (Path.link Path.admin_answers ())

let actions (l : Lang.t) (x : A.answers) =
  Option.fold ~none:[]
    ~some:(fun (f : _ D.Form.t) ->
      [
        Forms.button_link
          (Path.link Path.admin_form f.id)
          [ txt l.answers.edit_form ];
      ])
    x.form
  @ Option.fold ~none:[]
      ~some:(fun (e : _ D.Event.t) ->
        [
          Forms.button_link
            (Path.link Path.admin_event e.id)
            [ txt l.answers.edit_event ];
          Forms.button_link
            (Path.with_query (Selection.for_event e.id)
               (Path.link Path.admin_responses ()))
            [ txt l.nav.responses ];
        ])
      x.event

let title (l : Lang.t) (x : A.answers) =
  match (x.form, x.event) with
  | Some f, _ -> D.Text.to_string (D.Localised.get l.language f.title)
  | None, Some e -> D.Text.to_string (D.Localised.get l.language e.title)
  | None, None -> ""

let view (x : A.answers) (selection : Selection.t) (ctx : Common.Context.t) =
  let answers = x.answers in
  let at ?option q =
    link { selection with question = Some (D.Form.Question.id q); option }
  in
  let chart ?chosen (D.Form.Question.Question q as question) =
    match q.kind with
    | Free ->
        Quotes.view ~empty:ctx.lang.answers.none_written
          (List.map
             (fun (u, t) -> (D.User.full_name u, D.Text.to_string t))
             (D.Form.Answer.written question x.audience answers))
    | One _ | Many _ ->
        Bars.view ~out_of:(List.length x.audience)
          (List.mapi
             (fun n ((c : _ D.Form.Choice.t), users) ->
               let nth = Ordinal.of_int (n + 1) in
               ( D.Text.to_string (D.Localised.get ctx.lang.language c.label),
                 List.length users,
                 at ?option:nth question,
                 chosen = nth ))
             (D.Form.Answer.by_choice question x.audience answers))
  in
  let roster question users =
    Table.view ~empty:ctx.lang.answers.nobody
      ~headers:
        [
          ctx.lang.table.guest;
          ctx.lang.households.household;
          ctx.lang.answers.answer;
        ]
      ~row:(fun ((h : D.Household.t), (u : _ D.User.t)) ->
        [
          [ txt (D.User.full_name u) ];
          [
            Forms.link
              (Path.link Path.admin_household h.id)
              [ txt (Record.Household.title h) ];
          ];
          [
            txt
              (Part.Question.answer ctx.lang answers u.id
                 (D.Form.Question.id question));
          ];
        ])
      (D.Household.within x.households (fun (u : _ D.User.t) -> u.id) users)
  in
  let detail (D.Form.Question.Question q as question) =
    let groups = D.Form.Answer.by_choice question x.audience answers in
    let chosen =
      Option.bind selection.option (fun o ->
          List.nth_opt groups (Ordinal.to_int o - 1))
    in
    Card.view
      (chart ?chosen:selection.option question
      ::
      (match (q.kind, chosen) with
      | Free, _ -> []
      | _, Some ((c : _ D.Form.Choice.t), users) ->
          [
            Stack.view ~dir:Row ~spread:true
              [
                h3
                  [
                    txt
                      (D.Text.to_string
                         (D.Localised.get ctx.lang.language c.label));
                  ];
                Forms.link (at question) [ txt ctx.lang.answers.everyone ];
              ];
            roster question users;
          ]
      | _, None -> [ roster question x.audience ]))
  in
  let asked = D.Form.questions x.forms in
  let current =
    match
      Option.bind selection.question (fun id ->
          List.find_opt (fun q -> D.Form.Question.id q = id) asked)
    with
    | Some q -> Some q
    | None -> List.nth_opt asked 0
  in
  Layout.admin ~title:(title ctx.lang x) ~actions:(actions ctx.lang x) ctx
    (match current with
    | None -> [ p [ txt ctx.lang.answers.no_questions ] ]
    | Some current ->
        [
          Tabs.view ~label:ctx.lang.forms.questions
            (List.map
               (fun question ->
                 ( D.Text.to_string
                     (D.Localised.get ctx.lang.language
                        (D.Form.Question.prompt question)),
                   at question,
                   D.Form.Question.id question = D.Form.Question.id current ))
               asked);
          detail current;
        ])
