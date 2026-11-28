open Common
module D = Domain

let lift = function
  | Ok v -> Lwt_result.return v
  | Error e -> Lwt_result.fail (Error.Backend e)

let form ~db =
  let* title = lift D.Profile.title in
  let* found = Form.Repo.builtin ~db D.Profile.form in
  match found with
  | Some (f : _ D.Form.form) ->
      let* () =
        if f.title = title then Lwt_result.return ()
        else Form.Repo.rename ~db f.id title
      in
      Lwt_result.return f.id
  | None ->
      Form.Repo.insert ~db
        {
          id = ();
          owner = Profile;
          builtin = Some D.Profile.form;
          title;
          questions = [];
        }

let question ~db form (D.Question.Question d as draft) =
  let name = Option.value ~default:"" d.builtin in
  let* found = Question.Repo.builtin ~db form name in
  match found with
  | None -> Lwt_result.map ignore (Question.Repo.insert ~db form draft)
  | Some old when Wire.Question.encode old = Wire.Question.encode draft ->
      Lwt_result.return ()
  | Some old -> (
      let revised = D.Question.revise old d.prompt d.kind in
      let* answers = Response.Repo.of_question ~db old in
      match D.Answer.migrate answers revised with
      | _, [] -> Response.Repo.revise ~db revised ~dropping:[]
      | _, lost ->
          Lwt_result.fail
            (Error.Conflict
               (Printf.sprintf
                  "built-in question %S changed in a way that would drop %d \
                   answers; keep the old options or migrate those answers \
                   first"
                  name (List.length lost))))

let ensure ~db =
  let* form = form ~db in
  let* questions = lift D.Profile.questions in
  each (question ~db form) questions
