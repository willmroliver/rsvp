open Sql

type db = Caqti_lwt.connection

let assemble ~db rows =
  let* choices =
    Choice.of_questions ~db (List.map (fun (_, (_, (q, _))) -> q) rows)
  in
  let* texts =
    Texts.of_ids ~db
      (List.map Domain.Localised.Id.of_int
         (List.map (fun (_, (prompt, _)) -> prompt) rows
         @ List.map (fun (_, (label, _)) -> label) choices))
  in
  Lwt.return
    (corrupt
       (Encoding.Decode.all (List.map (Question.decode texts choices) rows)))

let get ~db q =
  let* row = Question.get ~db q in
  let* questions = assemble ~db [ row ] in
  Lwt.return
    (Option.to_result ~none:Error.Not_found
       (Option.map snd (List.nth_opt questions 0)))

let list ~db =
  Lwt_result.map (List.map snd)
    (Lwt_result.bind (Question.list ~db) (assemble ~db))

let of_forms ~db forms =
  Lwt_result.bind (Question.of_forms ~db forms) (assemble ~db)

let form = Question.form

let builtin ~db form name =
  Lwt_result.map
    (fun questions -> Option.map snd (List.nth_opt questions 0))
    (Lwt_result.bind (Question.builtin ~db form name) (assemble ~db))

let insert_choice ~db q (n, (c : Domain.Form.Choice.(draft t))) =
  let* label = Texts.insert ~db c.label in
  Choice.insert ~db q n c label

let insert ~db form (Domain.Form.Question.Question d as q) =
  transaction db (fun () ->
      let* siblings = Question.of_forms ~db [ form ] in
      let* prompt = Texts.insert ~db d.prompt in
      let* id = Question.insert ~db form q prompt (List.length siblings) in
      let* () =
        Port.each (insert_choice ~db id)
          (List.mapi (fun n c -> (n, c)) (Domain.Form.Question.choices d.kind))
      in
      Lwt_result.return id)

let update ~db (Domain.Form.Question.Question q as question) =
  let* _, (prompt, _) = Question.get ~db q.id in
  let* () =
    Texts.update ~db { id = Domain.Localised.Id.of_int prompt; text = q.prompt }
  in
  let* () = Question.update ~db question (Domain.Localised.Id.of_int prompt) in
  let* stored =
    Choice.of_questions ~db [ Domain.Form.Question.Id.to_int q.id ]
  in
  let labels =
    List.map
      (fun (_, (label, (key, _))) ->
        (Domain.Form.Choice.Id.of_int key, Domain.Localised.Id.of_int label))
      stored
  in
  let kept, added =
    List.partition_map
      (fun (n, (c : _ Domain.Form.Choice.t)) ->
        match
          Option.bind c.id (fun id ->
              Option.map (fun label -> (id, label)) (List.assoc_opt id labels))
        with
        | Some (id, label) -> Either.Left (n, { c with id }, label)
        | None -> Right (n, { c with id = () }))
      (List.mapi (fun n c -> (n, c)) (Domain.Form.Question.choices q.kind))
  in
  let* () =
    Choice.delete ~db q.id
      ~except:(List.map (fun (_, (c : _ Domain.Form.Choice.t), _) -> c.id) kept)
  in
  let* () =
    Port.each
      (fun (n, (c : _ Domain.Form.Choice.t), label) ->
        let* () = Texts.update ~db { id = label; text = c.label } in
        Choice.update ~db n c)
      kept
  in
  let* () = Port.each (insert_choice ~db q.id) added in
  Texts.delete_unused ~db

let reorder = Question.reorder

let delete ~db q =
  transaction db (fun () ->
      let* () = Question.delete ~db q in
      Texts.delete_unused ~db)
