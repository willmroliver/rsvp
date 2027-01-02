open Tyxml.Html
open Platform.Ui
module Selection = Wire.Selection
module Ordinal = Selection.Ordinal

let link (selection : Selection.t) =
  Path.with_query (Selection.encode selection) (Path.link Path.admin_answers ())

let actions (l : Lang.t) (v : Core.Admin.Responses.answers) =
  Option.fold ~none:[]
    ~some:(fun (f : _ Domain.Form.t) ->
      [
        Forms.button_link
          (Path.link Path.admin_form f.id)
          [ Icon.(view Pencil); txt l.answers.edit_form ];
      ])
    v.form
  @ Option.fold ~none:[]
      ~some:(fun (e : _ Domain.Event.t) ->
        [
          Forms.button_link
            (Path.link Path.admin_event e.id)
            [ Icon.(view Pencil); txt l.answers.edit_event ];
          Forms.button_link
            (Path.with_query (Selection.for_event e.id)
               (Path.link Path.admin_responses ()))
            [ Icon.(view AccountCheckOutline); txt l.nav.responses ];
        ])
      v.event

let title (l : Lang.t) (v : Core.Admin.Responses.answers) =
  match (v.form, v.event) with
  | Some f, _ -> Domain.Text.local l.language f.title
  | None, Some e -> Domain.Text.local l.language e.title
  | None, None -> ""

let preview = 12

let view (v : Core.Admin.Responses.answers) (selection : Selection.t)
    (ctx : Common.Context.t) =
  let answers = v.answers in
  let at ?option q =
    link { selection with question = Some (Domain.Form.Question.id q); option }
  in
  let chart ?chosen (Domain.Form.Question.Question q as question) groups =
    match q.kind with
    | Free ->
        Quotes.view ~empty:ctx.lang.answers.nobody_has_written
          (List.map
             (fun (u, t) -> (Domain.User.full_name u, Domain.Text.to_string t))
             (Domain.Form.Answer.written question v.audience answers))
    | Photos -> (
        let selection =
          Option.fold ~none:Domain.Photo.Everything
            ~some:(fun (f : _ Domain.Form.t) -> Domain.Photo.Answered f.id)
            v.form
        in
        match v.photos with
        | [] -> p [ txt ctx.lang.answers.nobody_yet ]
        | photos ->
            Stack.view
              [
                Part.Photo.grid ctx ~link:(Photos.photo selection)
                  (List.filteri (fun i _ -> i < preview) photos);
                p
                  [
                    Forms.button_link
                      (Part.Photo.with_selection selection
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
        Bars.view ~out_of:(List.length v.audience)
          (List.mapi
             (fun n ((c : _ Domain.Form.Choice.t), users) ->
               let nth = Ordinal.of_int (n + 1) in
               ( Domain.Text.local ctx.lang.language c.label,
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
      ~row:(fun ((h : Domain.Household.t), (u : Domain.User.t)) ->
        [
          [ txt (Domain.User.full_name u) ];
          [
            Forms.link
              (Path.link Path.admin_household h.id)
              [ txt (Record.Household.title h) ];
          ];
          [
            txt
              (Part.Question.answer ctx.lang answers u.id
                 (Domain.Form.Question.id question));
          ];
        ])
      (Domain.Household.pair v.households Domain.User.id users)
  in
  let detail ((Domain.Form.Question.Question q as question), groups) =
    let chosen =
      Option.bind selection.option (fun o ->
          List.nth_opt groups (Ordinal.to_int o - 1))
    in
    Card.view
      (chart ?chosen:selection.option question groups
      ::
      (match (q.kind, chosen) with
      | (Free | Photos), _ -> []
      | _, Some ((c : _ Domain.Form.Choice.t), users) ->
          [
            Stack.view ~dir:Row ~spread:true
              [
                h3 [ txt (Domain.Text.local ctx.lang.language c.label) ];
                Forms.link (at question) [ txt ctx.lang.answers.show_everyone ];
              ];
            roster question users;
          ]
      | _, None -> [ roster question v.audience ]))
  in
  Layout.admin ~title:(title ctx.lang v) ~actions:(actions ctx.lang v) ctx
    (match v.question with
    | None -> [ p [ txt ctx.lang.answers.no_questions ] ]
    | Some ((current, _) as shown) ->
        [
          Tabs.view ~label:ctx.lang.forms.questions
            (List.map
               (fun question ->
                 ( Domain.Text.local ctx.lang.language
                     (Domain.Form.Question.prompt question),
                   at question,
                   Domain.Form.Question.id question
                   = Domain.Form.Question.id current ))
               (Domain.Form.questions v.forms));
          detail shown;
        ])
