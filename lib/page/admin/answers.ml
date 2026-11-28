open Tyxml.Html
open Html
open Component
module D = Domain
module A = Core.Admin
module Selection = Wire.Answers
module Ordinal = Selection.Ordinal

let link (selection : Selection.t) =
  Path.with_query (Selection.encode selection) (Path.link Path.admin_answers ())

let actions (x : A.answers) =
  Option.fold ~none:[]
    ~some:(fun (f : _ D.Form.form) ->
      [ Forms.button_link (Path.link Path.admin_form f.id) [ txt "Edit form" ] ])
    x.form
  @ Option.fold ~none:[]
      ~some:(fun (e : _ D.Event.event) ->
        [
          Forms.button_link
            (Path.link Path.admin_event e.id)
            [ txt "Edit event" ];
          Forms.button_link
            (Path.with_query (Selection.for_event e.id)
               (Path.link Path.admin_responses ()))
            [ txt "Responses" ];
        ])
      x.event

let title (x : A.answers) =
  match (x.form, x.event) with
  | Some f, _ -> D.Text.to_string f.title
  | None, Some e -> D.Text.to_string e.title
  | None, None -> ""

let view (x : A.answers) (selection : Selection.t) ctx =
  let audience = List.map (fun (a : A.attendee) -> a.guest.id) x.audience in
  let answers =
    List.filter
      (fun (D.Answer.Answer a) -> List.mem a.guest audience)
      x.overview.answers
  in
  let at ?option q =
    link { selection with question = Some (D.Question.id q); option }
  in
  let name id =
    List.find_map
      (fun (a : A.attendee) ->
        if a.guest.id = id then Some (D.Guest.full_name a.guest) else None)
      x.audience
    |> Option.value ~default:""
  in
  let chart ?chosen (D.Question.Question q as question) =
    match q.kind with
    | Free ->
        Quotes.view ~empty:"Nobody has written anything yet."
          (List.map
             (fun (g, t) -> (name g, D.Text.to_string t))
             (D.Answer.written question answers))
    | One _ | Many _ ->
        Bars.view ~out_of:(List.length x.audience)
          (List.mapi
             (fun n (o, guests) ->
               let nth = Ordinal.of_int (n + 1) in
               ( D.Text.to_string o,
                 List.length guests,
                 at ?option:nth question,
                 chosen = nth ))
             (D.Answer.by_option question answers))
  in
  let roster question guests =
    Table.view ~empty:"Nobody yet"
      ~headers:[ "Guest"; "Household"; "Answer" ]
      ~row:(fun (a : A.attendee) ->
        [
          [ txt (D.Guest.full_name a.guest) ];
          [
            Forms.link
              (Path.link Path.admin_household a.household.id)
              [ txt (Record.Household.title a.household) ];
          ];
          [
            txt
              (Part.Question.answer answers a.guest.id (D.Question.id question));
          ];
        ])
      (List.filter
         (fun (a : A.attendee) -> List.mem a.guest.id guests)
         x.audience)
  in
  let detail (D.Question.Question q as question) =
    let groups = D.Answer.by_option question answers in
    let chosen =
      Option.bind selection.option (fun o ->
          List.nth_opt groups (Ordinal.to_int o - 1))
    in
    Card.view
      (chart ?chosen:selection.option question
      ::
      (match (q.kind, chosen) with
      | Free, _ -> []
      | _, Some (o, guests) ->
          [
            Stack.view ~dir:Row ~spread:true
              [
                h3 [ txt (D.Text.to_string o) ];
                Forms.link (at question) [ txt "Show everyone" ];
              ];
            roster question guests;
          ]
      | _, None -> [ roster question audience ]))
  in
  let asked = D.Form.questions x.forms in
  let current =
    match
      Option.bind selection.question (fun id ->
          List.find_opt (fun q -> D.Question.id q = id) asked)
    with
    | Some q -> Some q
    | None -> List.nth_opt asked 0
  in
  Layout.admin ~title:(title x) ~actions:(actions x) ctx
    (match current with
    | None -> [ p [ txt "No questions here yet." ] ]
    | Some current ->
        [
          Tabs.view ~label:"Questions"
            (List.map
               (fun question ->
                 ( D.Text.to_string (D.Question.prompt question),
                   at question,
                   D.Question.id question = D.Question.id current ))
               asked);
          detail current;
        ])
