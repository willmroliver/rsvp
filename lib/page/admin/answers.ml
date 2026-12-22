open Tyxml.Html
open Platform.Ui
module D = Domain
module Selection = Wire.Selection
module Ordinal = Selection.Ordinal

let link (selection : Selection.t) =
  Path.with_query (Selection.encode selection) (Path.link Path.admin_answers ())

let actions (l : Lang.t) (x : Core.Admin.Responses.answers) =
  Option.fold ~none:[]
    ~some:(fun (f : _ D.Form.t) ->
      [
        Forms.button_link
          (Path.link Path.admin_form f.id)
          [ Icon.(view Pencil); txt l.answers.edit_form ];
      ])
    x.form
  @ Option.fold ~none:[]
      ~some:(fun (e : _ D.Event.t) ->
        [
          Forms.button_link
            (Path.link Path.admin_event e.id)
            [ Icon.(view Pencil); txt l.answers.edit_event ];
          Forms.button_link
            (Path.with_query (Selection.for_event e.id)
               (Path.link Path.admin_responses ()))
            [ Icon.(view AccountCheckOutline); txt l.nav.responses ];
        ])
      x.event

let title (l : Lang.t) (x : Core.Admin.Responses.answers) =
  match (x.form, x.event) with
  | Some f, _ -> D.Text.local l.language f.title
  | None, Some e -> D.Text.local l.language e.title
  | None, None -> ""

let preview = 12

let view (x : Core.Admin.Responses.answers) (selection : Selection.t)
    (ctx : Common.Context.t) =
  let answers = x.answers in
  let at ?option q =
    link { selection with question = Some (D.Form.Question.id q); option }
  in
  let chart ?chosen (D.Form.Question.Question q as question) groups =
    match q.kind with
    | Free ->
        Quotes.view ~empty:ctx.lang.answers.nobody_has_written
          (List.map
             (fun (u, t) -> (D.User.full_name u, D.Text.to_string t))
             (D.Form.Answer.written question x.audience answers))
    | Photos -> (
        let selection =
          Option.fold ~none:D.Photo.Everything
            ~some:(fun (f : _ D.Form.t) -> D.Photo.Answered f.id)
            x.form
        in
        match x.photos with
        | [] -> p [ txt ctx.lang.answers.nobody_yet ]
        | photos ->
            Stack.view
              [
                Part.Photo.grid ctx ~link:(Photos.photo selection)
                  (List.filteri (fun i _ -> i < preview) photos);
                p
                  [
                    Forms.button_link
                      (Part.Photo.within selection
                         (Path.link Path.admin_photos ()))
                      [
                        Icon.(view ImageMultipleOutline);
                        txt
                          (ctx.lang.answers.see_the_photos
                             ~count:(List.length photos));
                      ];
                  ];
              ])
    | One _ | Many _ ->
        Bars.view ~out_of:(List.length x.audience)
          (List.mapi
             (fun n ((c : _ D.Form.Choice.t), users) ->
               let nth = Ordinal.of_int (n + 1) in
               ( D.Text.local ctx.lang.language c.label,
                 List.length users,
                 at ?option:nth question,
                 chosen = nth ))
             groups)
  in
  let roster question users =
    Table.view ~empty:ctx.lang.answers.nobody_yet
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
  let detail ((D.Form.Question.Question q as question), groups) =
    let chosen =
      Option.bind selection.option (fun o ->
          List.nth_opt groups (Ordinal.to_int o - 1))
    in
    Card.view
      (chart ?chosen:selection.option question groups
      ::
      (match (q.kind, chosen) with
      | (Free | Photos), _ -> []
      | _, Some ((c : _ D.Form.Choice.t), users) ->
          [
            Stack.view ~dir:Row ~spread:true
              [
                h3 [ txt (D.Text.local ctx.lang.language c.label) ];
                Forms.link (at question) [ txt ctx.lang.answers.show_everyone ];
              ];
            roster question users;
          ]
      | _, None -> [ roster question x.audience ]))
  in
  Layout.admin ~title:(title ctx.lang x) ~actions:(actions ctx.lang x) ctx
    (match x.question with
    | None -> [ p [ txt ctx.lang.answers.no_questions ] ]
    | Some ((current, _) as shown) ->
        [
          Tabs.view ~label:ctx.lang.forms.questions
            (List.map
               (fun question ->
                 ( D.Text.local ctx.lang.language
                     (D.Form.Question.prompt question),
                   at question,
                   D.Form.Question.id question = D.Form.Question.id current ))
               (D.Form.questions x.forms));
          detail shown;
        ])
